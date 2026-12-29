forecast_names <- c(
  moving_average = "Moving Average", weighted_average = "Weighted Moving Average",
  simple_smoothing = "Simple Exponential Smoothing", quick_seasonal = "Quick and Dirty Seasonal Factors",
  holt = "Holt's Method", decomposition = "Seasonal Decomposition", winters = "Winters' Method",
  ar = "AR", ma = "MA", arma = "ARMA", arima = "ARIMA"
)

forecast_box <- c("ar", "ma", "arma", "arima")
forecast_smooth <- c("simple_smoothing", "holt", "winters")
forecast_seasonal <- c("quick_seasonal", "decomposition", "winters")

forecast_metrics <- function(actual, predicted) {
  valid <- is.finite(actual) & is.finite(predicted)
  error <- predicted[valid] - actual[valid]
  nonzero <- actual[valid] != 0
  measure <- function(x) if (length(x)) mean(x) else NA_real_
  c(Count = sum(valid), MAPE_count = sum(nonzero), MAD = measure(abs(error)),
    MSE = measure(error^2), MAPE = 100 * measure(abs(error[nonzero] / actual[valid][nonzero])))
}

forecast_center <- function(y, m) {
  weights <- if (m %% 2L) rep(1 / m, m) else c(.5, rep(1, m - 1L), .5) / m
  as.numeric(stats::filter(y, weights, sides = 2))
}

forecast_season_slot <- function(i, m) (i - 1L) %% m + 1L

forecast_season_fit <- function(y, m, variant, quick = FALSE, pad_edges = FALSE) {
  n <- length(y)
  slot <- forecast_season_slot(seq_len(n), m)
  mult <- variant == "Multiplicative"
  analysis_require(n >= 2L * m, "Seasonal models need at least two complete seasonal cycles.")
  if (mult) analysis_require(all(y > 0), "Multiplicative seasonality requires strictly positive observations.")
  baseline <- if (quick) rep(mean(y), n) else forecast_center(y, m)
  if (pad_edges && !quick) {
    available <- which(is.finite(baseline))
    baseline[seq_len(min(available) - 1L)] <- mean(head(baseline[available], 2L))
    if (max(available) < n) baseline[seq.int(max(available) + 1L, n)] <- mean(tail(baseline[available], 2L))
  }
  ratios <- if (mult) y / baseline else y - baseline
  raw <- vapply(seq_len(m), function(s) mean(ratios[slot == s], na.rm = TRUE), numeric(1))
  analysis_require(all(is.finite(raw)), "Seasonal indices could not be computed from the available cycles.")
  factors <- if (mult) raw / mean(raw) else raw - mean(raw)
  adjusted <- if (mult) y / factors[slot] else y - factors[slot]
  trend <- if (quick) c(mean(y), 0) else unname(coef(lm(adjusted ~ seq_len(n))))
  list(factors = factors, raw = raw, ratios = ratios, baseline = baseline, adjusted = adjusted,
       trend = trend, averages = vapply(seq_len(m), function(s) mean(y[slot == s]), numeric(1)))
}

forecast_seed <- function(y, method, p) {
  mult <- p$variant == "Multiplicative"
  m <- p$season
  if (method == "winters" && mult) {
    analysis_require(all(y > 0), "Multiplicative Winters requires strictly positive observations.")
  }
  if (p$initialization == "Manual") {
    factors <- if (method == "winters") p$factors else 0
    analysis_require(is.finite(p$level) && (method == "simple_smoothing" || is.finite(p$slope)),
                     "Enter finite initial states.")
    if (method == "winters") {
      analysis_require(length(factors) == m && all(is.finite(factors)), "Enter one initial factor per seasonal position.")
      if (mult) analysis_require(all(factors > 0) && p$level > 0, "Initial level and factors must be positive.")
    }
    return(list(level = p$level, slope = if (method == "simple_smoothing") 0 else p$slope,
                factor = factors, start = 0L))
  }
  k <- if (method == "winters") 2L * m else p$baseline
  analysis_require(k >= 2L && k < length(y), sprintf("At least %s observations are needed after allowing for initialization.", k + 1L))
  initial <- y[seq_len(k)]
  fit <- if (method == "simple_smoothing") lm(initial ~ 1) else lm(initial ~ seq_len(k))
  trend <- if (method == "simple_smoothing") 0 else unname(coef(fit)[2L])
  factors <- 0
  if (method == "winters") {
    line <- fitted(fit)
    if (mult) analysis_require(all(line > 0), "The initialization trend must be positive for multiplicative Winters.")
    ratios <- if (mult) initial / line else initial - line
    factors <- rowMeans(matrix(ratios, nrow = m))
    factors <- if (mult) factors / mean(factors) else factors - mean(factors)
  }
  list(level = tail(fitted(fit), 1L), slope = trend, factor = factors, start = k)
}

forecast_smoothing_fit <- function(y, h, method, p) {
  n <- length(y)
  keys <- head(c("alpha", "beta", "gamma"), match(method, c("simple_smoothing","holt","winters")))
  coefficients <- unlist(p[keys])
  analysis_require(length(coefficients) == length(keys) && all(is.finite(coefficients) & coefficients >= 0 & coefficients <= 1),
                   "Smoothing constants must be between zero and one.")
  seed <- forecast_seed(y, method, p)
  seasonal <- method == "winters"
  mult <- seasonal && p$variant == "Multiplicative"
  level <- seed$level
  trend <- seed$slope
  season <- seed$factor
  steps <- matrix(NA_real_, n, 5L, dimnames = list(NULL,
                   c("Previous_level","Previous_trend","Level","Trend","Seasonal")))
  fitted <- rep(NA_real_, n)
  for (i in seq.int(seed$start + 1L, n)) {
    slot <- forecast_season_slot(i, length(season))
    s <- season[slot]
    baseline <- level + trend
    steps[i, 1:2] <- c(level, trend)
    fitted[i] <- if (mult) baseline * s else baseline + s
    net <- if (mult) y[i] / s else y[i] - s
    updated <- p$alpha * net + (1 - p$alpha) * baseline
    if (method != "simple_smoothing") trend <- p$beta * (updated - level) + (1 - p$beta) * trend
    if (seasonal) {
      if (mult) analysis_require(updated > 0, "Multiplicative Winters produced a nonpositive level.")
      observed <- if (mult) y[i] / updated else y[i] - updated
      season[slot] <- p$gamma * observed + (1 - p$gamma) * s
      if (isTRUE(p$normalize_season)) season <- if (mult) season/mean(season) else season-mean(season)
    }
    level <- updated
    steps[i, 3:5] <- c(level, trend, season[slot])
  }
  future <- level + seq_len(h) * trend
  s <- season[forecast_season_slot(n + seq_len(h), length(season))]
  future <- if (mult) future * s else future + s
  list(fitted = fitted, future = future, steps = as.data.frame(steps),
       initial = data.frame(Level = seed$level, Slope = seed$slope, Baseline_periods = seed$start),
       seasonal = if (seasonal) data.frame(Position = seq_along(season), Initial = seed$factor, Final = season))
}

forecast_correlogram <- function(y, lag_max) {
  y <- y[is.finite(y)]
  if (length(y) < 4L || max(y) == min(y)) return(data.frame())
  k <- min(lag_max, length(y) - 1L)
  bound <- qnorm(.975) / sqrt(length(y))
  a <- as.numeric(acf(y, lag.max = k, plot = FALSE)$acf)[-1L]
  p <- as.numeric(pacf(y, lag.max = k, plot = FALSE)$acf)
  data.frame(Lag = seq_len(k), ACF = a, PACF = p, Lower = -bound, Upper = bound,
             ACF_flag = abs(a) > bound, PACF_flag = abs(p) > bound)
}

forecast_box_fit <- function(y, h, p) {
  n <- length(y)
  order <- p$order
  d <- order[2L]
  analysis_require(n - d > max(7L, 2L * sum(order[c(1, 3)]) + 3L), "Too few observations for this model order.")
  analysis_require(diff(range(y)) > 0, "Box–Jenkins fitting needs a nonconstant series.")
  model <- tryCatch(suppressWarnings(stats::arima(y, order = order, method = "ML")), error = function(e) {
    stop_data(paste("Model estimation failed.", conditionMessage(e)))
  })
  analysis_require(model$code == 0L && is.finite(model$aic), "Maximum likelihood estimation did not converge.")
  projection <- tryCatch(suppressWarnings(stats::predict(model, n.ahead = h)), error = function(e) {
    stop_data(paste("Model prediction failed.", conditionMessage(e)))
  })
  analysis_require(all(is.finite(projection$pred)) && all(is.finite(projection$se)), "The model produced invalid forecasts.")
  residual <- as.numeric(residuals(model))
  fitted <- y - residual
  if (d > 0L) {
    fitted[seq_len(d)] <- NA_real_
    residual[seq_len(d)] <- NA_real_
  }
  k <- length(model$coef) + 1L
  effective_n <- n - d
  lag <- min(p$lag, floor(effective_n / 4))
  df <- sum(order[c(1, 3)])
  cleaned <- residual[seq.int(d + 1L, n)]
  lb <- if (lag > df) stats::Box.test(cleaned, lag, "Ljung-Box", fitdf = df) else NULL
  co <- model$coef
  variance <- diag(model$var.coef)
  valid_se <- is.finite(variance) & variance >= 0
  standard_errors <- rep(NA_real_, length(variance))
  standard_errors[valid_se] <- sqrt(variance[valid_se])
  terms <- if (length(co)) names(co) else character()
  ar <- co[startsWith(terms, "ar")]
  ma <- co[startsWith(terms, "ma")]
  stable <- function(values, sign) if (!length(values)) TRUE else all(Mod(polyroot(c(1, sign * values))) > 1)
  equation <- function(values, term) paste(sprintf("%+.5f %s[t-%s]", values, term, seq_along(values)), collapse = " ")
  course_ma <- rep(NA_real_, length(co))
  course_ma[startsWith(terms, "ma")] <- -unname(ma)
  series_definition <- if (d > 0L) sprintf("z[t] is demand after %d order(s) of differencing. The model has no drift.", d) else
    sprintf("z[t] is demand minus the estimated mean (%.5f).", unname(co[["intercept"]]))
  list(fitted = fitted, future = as.numeric(projection$pred), se = as.numeric(projection$se), residual = residual,
       coefficients = data.frame(Term = terms, Estimate = unname(co), SE = standard_errors,
                                 Course_MA_b = course_ma, row.names = NULL),
       diagnostics = c(AIC = model$aic, AICc = if (effective_n > k + 1L) model$aic + 2*k*(k+1)/(effective_n-k-1) else Inf,
                       BIC = -2 * as.numeric(logLik(model)) + log(effective_n) * k,
                       Log_likelihood = as.numeric(logLik(model)), Innovation_variance = model$sigma2,
                       Residual_mean = mean(cleaned), Residual_variance = var(cleaned),
                       Ljung_Box_p = if (is.null(lb)) NA_real_ else lb$p.value, Ljung_Box_lag = lag,
                       Stationary_AR = stable(ar, -1), Invertible_MA = stable(ma, 1),
                       Valid_coefficient_SE = all(valid_se)),
       equation = paste(c("z[t] = e[t]", equation(ar, "z"), equation(ma, "e"))[c(TRUE, length(ar) > 0L, length(ma) > 0L)], collapse = " "),
       series_definition = series_definition)
}

forecast_fit <- function(y, h, method, p, historical = TRUE) {
  n <- length(y)
  analysis_require(n >= 3L && all(is.finite(y)), "Enter at least three complete numeric observations.")
  if (method %in% forecast_box) return(forecast_box_fit(y, h, p))
  if (method %in% forecast_smooth) return(forecast_smoothing_fit(y, h, method, p))
  if (method %in% c("moving_average", "weighted_average")) {
    k <- analysis_integer(p$window, 1L, n - 1L, "Window")
    w <- if (method == "moving_average") rep(1 / k, k) else p$weights
    analysis_require(length(w) == k && all(is.finite(w)) && all(w >= 0) && abs(sum(w) - 1) < 1e-7,
                     "Enter one nonnegative weight per lag. Weights must sum to one, most recent first.")
    values <- c(y, rep(NA_real_, h))
    fitted <- rep(NA_real_, n + h)
    for (i in seq.int(k + 1L, n + h)) {
      fitted[i] <- sum(values[i - seq_len(k)] * w)
      if (i > n) {
        if (method == "moving_average") fitted[i] <- mean(tail(y, k))
        values[i] <- fitted[i]
      }
    }
    return(list(fitted = head(fitted, n), future = tail(fitted, h),
                steps = as.data.frame(setNames(lapply(seq_len(k), function(lag) {
                  c(rep(NA_real_, lag), head(y, -lag)) * w[lag]
                }), paste0("Weighted_lag_", seq_len(k))))))
  }
  m <- p$season
  quick <- method == "quick_seasonal"
  mult <- p$variant == "Multiplicative" || quick
  seasonal_fit <- function(values) forecast_season_fit(values, m, if (mult) "Multiplicative" else "Additive", quick, isTRUE(p$pad_edges))
  components <- seasonal_fit(y)
  predict_at <- function(fit, index) {
    base <- fit$trend[1] + fit$trend[2] * index
    factor <- fit$factors[forecast_season_slot(index, m)]
    if (mult) base * factor else base + factor
  }
  fitted <- rep(NA_real_, n)
  if (historical && n > 2L*m) {
    # Reestimate from earlier data for each historical forecast.
    for (i in seq.int(2L*m + 1L, n)) {
      fitted[i] <- tryCatch(predict_at(seasonal_fit(head(y, i - 1L)), i), ppc_data_error = function(e) NA_real_)
    }
  }
  moving_average <- if (quick) rep(NA_real_, n) else
    c(as.numeric(stats::filter(y, rep(1/m, m), sides = 1)))
  list(fitted = fitted, future = predict_at(components, n + seq_len(h)),
       steps = data.frame(Moving_average = moving_average, Centered_average = components$baseline,
                          Ratio_or_difference = components$ratios, Deseasonalized = components$adjusted,
                          Trend = components$trend[1] + components$trend[2] * seq_len(n),
                          Seasonal = components$factors[forecast_season_slot(seq_len(n), m)]),
       seasonal = data.frame(Position = seq_len(m), Seasonal_average = components$averages,
                             Raw_index = components$raw, Normalized_index = components$factors))
}
