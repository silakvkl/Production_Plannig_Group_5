forecast_defaults <- function() {
  list(window = 3L, max_window = 8L, weights = c(.5, .3, .2), alpha = .2, beta = .1, gamma = .1,
       baseline = 4L, initialization = "Regression", level = 100, slope = 0, factors = 1,
       season = 4L, variant = "Multiplicative", order = c(1L, 0L, 1L),
       max_order = c(2L, 2L, 2L), auto_difference = TRUE, lag = 16L, metric = "MAD")
}

forecast_difference <- function(y, limit) {
  if (limit == 0L) return(0L)
  for (d in seq_len(limit) - 1L) {
    z <- if (d == 0L) y else diff(y, differences = d)
    if (length(z) < 8L || diff(range(z)) == 0) return(d)
    a1 <- as.numeric(acf(z, lag.max = 1, plot = FALSE)$acf)[2]
    trend_strength <- abs(cor(seq_along(z), z))
    if (a1 < .7 && trend_strength < .65) return(d)
  }
  limit
}

forecast_class_order <- function(method, order) {
  if (method == "ar") return(c(order[1L], 0L, 0L))
  if (method == "ma") return(c(0L, 0L, order[3L]))
  if (method == "arma") return(c(order[1L], 0L, order[3L]))
  order
}

forecast_calibrate <- function(y, method, p, automatic) {
  n <- length(y)
  if (method %in% forecast_seasonal) p$season <- analysis_integer(p$season, 2, 52, "Seasonal frequency")
  if (method %in% forecast_smooth && method != "winters" && p$initialization == "Regression") {
    p$baseline <- analysis_integer(p$baseline, 2, min(104L, n-1L), "Regression baseline")
  }
  if (method %in% forecast_box) {
    p$order <- forecast_class_order(method, p$order)
    if (method == "arima" && p$auto_difference) p$order[2L] <- forecast_difference(y, p$max_order[2L])
    if (!automatic) {
      p$order <- vapply(seq_along(p$order), function(i) {
        analysis_integer(p$order[i], 0L, c(8L,2L,8L)[i], c("AR order","Differencing order","MA order")[i])
      }, integer(1))
      if (method %in% c("ar", "arma")) analysis_require(p$order[1L] >= 1L, "This model requires p of at least one.")
      if (method %in% c("ma", "arma")) analysis_require(p$order[3L] >= 1L, "This model requires q of at least one.")
      return(list(p = p, status = "Manual orders; coefficients estimated by maximum likelihood", criterion = "Maximum likelihood", score = NA_real_))
    }
    p$max_order[1L] <- if (method == "ma") 1L else analysis_integer(p$max_order[1L], 1L, 5L, "Maximum p")
    p$max_order[3L] <- if (method == "ar") 1L else analysis_integer(p$max_order[3L], 1L, 5L, "Maximum q")
    ps <- if (method == "ma") 0L else seq.int(as.integer(method %in% c("ar", "arma")), p$max_order[1L])
    qs <- if (method == "ar") 0L else seq.int(as.integer(method %in% c("ma", "arma")), p$max_order[3L])
    orders <- expand.grid(p = ps, q = qs)
    complexity <- orders$p + orders$q
    usable <- complexity <= min(5L, floor((n - 4L)/3L)) & n - p$order[2L] > pmax(7L, 2L * complexity + 3L)
    orders <- orders[usable, , drop = FALSE]
    analysis_require(nrow(orders) > 0L, "There are too few observations for the selected search range.")
    complexity <- complexity[usable]
    # Score every order over the same training observations beyond initialization.
    window <- seq.int(p$order[2L] + max(complexity) + 2L, n)
    candidates <- lapply(seq_len(nrow(orders)), function(i) {
      candidate <- p
      candidate$order[c(1L, 3L)] <- unlist(orders[i, ], use.names = FALSE)
      model <- analysis_attempt(function() forecast_box_fit(y, 1L, candidate))
      score <- if (is.null(model$error)) forecast_metrics(y[window], model$fitted[window])[[p$metric]] else NA_real_
      list(p = candidate, score = score)
    })
    scores <- vapply(candidates, function(candidate) candidate$score, numeric(1))
    analysis_require(any(is.finite(scores)), "No Box–Jenkins order returned a usable training error within the selected search range.")
    winner <- candidates[[order(scores, complexity)[1L]]]
    return(c(winner, list(status = sprintf("Compared %s orders over training periods %s–%s at d = %s.",
                                           nrow(orders), min(window), max(window), p$order[2L]),
                          criterion = p$metric)))
  }
  if (!automatic || method %in% c("quick_seasonal", "decomposition")) {
    return(list(p = p, status = "Configured inputs", criterion = "None", score = NA_real_))
  }
  max_window <- if (method %in% forecast_smooth) 1L else min(analysis_integer(p$max_window, 1L, 24L, "Maximum window"), n - 2L)
  first_score <- if (method %in% forecast_smooth) 1L else max_window + 1L
  score <- function(candidate) {
    evaluated <- analysis_attempt(function() forecast_fit(y, 1L, method, candidate, historical = FALSE))
    if (!is.null(evaluated$error)) return(1e50)
    observations <- seq.int(first_score, n)
    value <- forecast_metrics(y[observations], evaluated$fitted[observations])[[p$metric]]
    if (is.finite(value)) value else 1e50
  }
  if (method %in% forecast_smooth) {
    keys <- head(c("alpha", "beta", "gamma"), match(method, c("simple_smoothing", "holt", "winters")))
    parameters <- function(x) {
      candidate <- p
      candidate[keys] <- as.list(x)
      candidate
    }
    starts <- c(.15, .5, .85)
    fits <- lapply(starts, function(start) optim(rep(start, length(keys)), function(x) score(parameters(x)),
                                                method = "L-BFGS-B", lower = 0, upper = 1,
                                                control = list(maxit = 100)))
    fit <- fits[[which.min(vapply(fits, function(x) x$value, numeric(1)))]]
    analysis_require(fit$value < 1e50, "Smoothing parameters could not be estimated with the selected criterion.")
    return(list(p = parameters(fit$par), score = fit$value, criterion = p$metric,
                status = paste(if (fit$convergence == 0L) "Converged" else "Best evaluated candidate",
                               "from three starts within [0, 1].")))
  }
  candidates <- lapply(seq_len(max_window), function(window) {
    candidate <- p
    candidate$window <- window
    if (method == "weighted_average") {
      weights <- function(logits) {
        z <- exp(c(0, logits))
        z / sum(z)
      }
      candidate$weights <- rep(1/window, window)
      if (window > 1L) {
        objective <- function(x) {
          proposed <- candidate
          proposed$weights <- weights(x)
          score(proposed)
        }
        fit <- optim(rep(0, window - 1L), objective, method = "L-BFGS-B", lower = -12, upper = 12,
                     control = list(maxit = 80))
        candidate$weights <- weights(fit$par)
      }
    }
    list(p = candidate, score = score(candidate))
  })
  scores <- vapply(candidates, function(x) x$score, numeric(1))
  analysis_require(any(scores < 1e50), "No window produced a usable error for the selected criterion.")
  c(candidates[[which.min(scores)]],
    list(criterion = p$metric, status = sprintf("Windows 1–%s evaluated over periods %s–%s", max_window, first_score, n)))
}

forecast_compare <- function(y, h, methods, p, automatic) {
  n <- length(y)
  hold <- min(max(3L, ceiling(n / 5)), 12L)
  initial <- n - hold
  analysis_require(initial >= 5L, "Use at least eight observations for a chronological comparison.")
  # All successful candidates receive the same origins and forecast steps.
  step <- min(h, hold, 4L)
  origins <- unique(as.integer(seq(initial, n - step, length.out = min(4L, n - step - initial + 1L))))
  candidates <- lapply(methods, function(method) analysis_attempt(function() {
    predictions <- lapply(origins, function(origin) {
      training <- y[seq_len(origin)]
      calibration <- forecast_calibrate(training, method, p, automatic)
      hit <- forecast_fit(training, step, method, calibration$p, historical = FALSE)$future
      data.frame(Origin = origin, Horizon = seq_len(step), Period_index = origin + seq_len(step),
                 Actual = y[origin + seq_len(step)], Forecast = hit)
    })
    predictions <- do.call(rbind, predictions)
    calibration <- forecast_calibrate(y, method, p, automatic)
    list(predictions = predictions, accuracy = forecast_metrics(predictions$Actual, predictions$Forecast),
         calibration = calibration)
  }))
  names(candidates) <- methods
  comparison <- do.call(rbind, lapply(methods, function(method) {
    candidate <- candidates[[method]]
    values <- if (is.null(candidate$error)) candidate$accuracy else forecast_metrics(numeric(), numeric())
    data.frame(Method = forecast_names[[method]], ID = method, as.list(values),
               Parameters = if (is.null(candidate$error)) forecast_parameter_text(method, candidate$calibration$p) else "",
               Windows = sprintf("%s–%s, %s step(s) per origin", min(origins), max(origins), step),
               Status = if (is.null(candidate$error)) "Evaluated" else candidate$error, check.names = FALSE)
  }))
  comparison <- comparison[order(comparison[[p$metric]], na.last = TRUE), , drop = FALSE]
  comparison$Rank <- ifelse(is.finite(comparison[[p$metric]]), seq_len(nrow(comparison)), NA_integer_)
  list(table = comparison, candidates = candidates, winner = comparison$ID[which(is.finite(comparison[[p$metric]]))[1L]])
}

forecast_first_look <- function(rows) {
  series <- forecast_input(rows)
  # Bound the work on upload while retaining the most recent complete history.
  y <- tail(series$y, 120L)
  p <- forecast_defaults()
  p$window <- min(p$window, length(y) - 1L)
  method <- "moving_average"
  score <- NULL
  if (length(y) >= 8L) {
    methods <- c("moving_average", "weighted_average", "simple_smoothing", "holt", forecast_box)
    if (series$type %in% c("months", "calendar_dates")) {
      p$season <- 12L
      methods <- c(methods, forecast_seasonal)
    }
    comparison <- forecast_compare(y, 1L, methods, p, automatic = FALSE)
    analysis_require(!is.na(comparison$winner), "There is no usable one-period comparison for this series.")
    method <- comparison$winner
    chosen <- comparison$table[comparison$table$ID == method, , drop = FALSE]
    score <- sprintf("Lowest one-period validation MAD of %.4g across %s usable assessments and %s evaluated methods.",
                     chosen$MAD, chosen$Count, sum(is.finite(comparison$table$MAD)))
  }
  calibration <- forecast_calibrate(y, method, p, automatic = FALSE)
  prediction <- forecast_fit(y, 1L, method, calibration$p, historical = FALSE)$future[1L]
  analysis_require(is.finite(prediction), "There is no finite one-period preview for this series.")
  list(method = method, prediction = prediction, period = forecast_periods(series, 1L),
       observations = length(y), score = score, window = p$window)
}

forecast_first_look_ui <- function(value, next_step = NULL) {
  if (!is.null(value$error)) return(p(value$error))
  tagList(
    p(tags$strong(forecast_names[[value$method]]), "is suggested.",
      if (is.null(value$score)) sprintf("At least eight observations are needed to rank methods. This preview uses a %s-period window.", value$window)
      else value$score),
    p(sprintf("Next-period preview (%s): %.5g. Based on the latest %s observations and standard settings.",
              value$period, value$prediction, value$observations)),
    next_step)
}

forecast_parameter_text <- function(method, p) {
  if (method %in% forecast_box) return(sprintf("(%s)", paste(p$order, collapse = ", ")))
  if (method == "moving_average") return(paste("Window", p$window))
  if (method == "weighted_average") return(paste("Weights", paste(round(p$weights, 4), collapse = ", ")))
  if (method %in% forecast_smooth) {
    keys <- head(c("alpha", "beta", "gamma"), match(method, c("simple_smoothing", "holt", "winters")))
    return(paste(paste(keys, round(unlist(p[keys]), 4), sep = "="), collapse = ", "))
  }
  paste("Frequency", p$season, p$variant)
}
