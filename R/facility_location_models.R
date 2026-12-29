location_points <- function(rows, weighted = TRUE) {
  analysis_require(nrow(rows) <= 120L, "Enter at most 120 points per table.")
  out <- data.frame(Site = analysis_labels(rows$site, "site"),
                    X = analysis_numbers(rows$x, "X coordinates", minimum = -.Machine$double.xmax),
                    Y = analysis_numbers(rows$y, "Y coordinates", minimum = -.Machine$double.xmax))
  if (weighted) {
    out$Weight <- analysis_numbers(rows$weight, "Loads or weights")
    analysis_require(sum(out$Weight) > 0 && is.finite(sum(out$Weight)), "Total load must be positive and finite.")
  }
  out
}

location_distance <- function(dx, dy, metric) {
  switch(metric,
    Rectilinear = abs(dx) + abs(dy),
    Euclidean = sqrt(dx^2 + dy^2),
    Chebyshev = pmax(abs(dx), abs(dy))
  )
}

location_close <- function(x, y, tolerance = 1e-9) abs(x - y) <= tolerance * pmax(abs(x), abs(y), 1)

location_factor_rating <- function(rows) {
  analysis_require(all(c("factor", "weight") %in% names(rows)) && ncol(rows) >= 3L, "Enter factor, weight and one score column per candidate.")
  analysis_require(nrow(rows) <= 120L && ncol(rows) <= 42L, "Enter at most 120 factors and 40 candidate sites.")
  factors <- analysis_labels(rows$factor, "factor")
  weight <- analysis_numbers(rows$weight, "Factor weights")
  total <- sum(weight)
  analysis_require(is.finite(total) && any(location_close(total, c(1, 100))),
                   sprintf("Weights must sum to 1 or 100. The current sum is %.8g.", total))
  sites <- setdiff(names(rows), c("factor", "weight"))
  scores <- vapply(rows[sites], analysis_numbers, numeric(nrow(rows)), "Scores", minimum = -.Machine$double.xmax)
  scores <- matrix(scores, nrow = nrow(rows), dimnames = list(factors, sites))
  contribution <- scores * (weight / total)
  result <- colSums(contribution)
  ordered <- order(-result)
  list(ranking = data.frame(Site = sites[ordered], Score = unname(result[ordered]),
                            Best = location_close(result[ordered], max(result))),
       details = data.frame(Factor = factors, Entered_weight = weight, Normalized_weight = weight / total,
                            contribution, check.names = FALSE, row.names = NULL))
}

location_break_even <- function(rows, volume) {
  sites <- analysis_labels(rows$site, "site")
  analysis_require(length(sites) <= 40L, "Enter up to 40 candidates.")
  fixed <- analysis_numbers(rows$fixed_cost, "Fixed costs")
  variable <- analysis_numbers(rows$variable_cost, "Variable costs")
  volume <- analysis_numbers(volume, "Annual production volume")
  cost <- function(q) fixed + variable * q
  best <- function(q) {
    values <- cost(q)
    sites[location_close(values, min(values))]
  }
  combinations <- if (length(sites) >= 2L) t(combn(seq_along(sites), 2L)) else matrix(integer(), 0L, 2L)
  first <- combinations[, 1L]
  second <- combinations[, 2L]
  parallel <- variable[first] == variable[second]
  crossover <- rep(NA_real_, length(first))
  crossover[!parallel] <- (fixed[second[!parallel]] - fixed[first[!parallel]]) /
    (variable[first[!parallel]] - variable[second[!parallel]])
  analysis_require(all(is.finite(cost(volume))) && all(is.finite(crossover[!parallel])),
                   "The entered cost lines or crossover volumes exceed the numeric range.")
  knots <- sort(unique(c(0, crossover[!is.na(crossover) & crossover >= 0])))
  upper <- c(knots[-1L], Inf)
  probe <- ifelse(is.finite(upper), knots + (upper - knots) / 2, knots + pmax(1, abs(knots)))
  analysis_require(all(is.finite(probe)) && all(is.finite(cost(max(probe)))), "The cost-line comparison exceeds the numeric range.")
  winners <- lapply(probe, best)
  winner_labels <- vapply(winners, paste, character(1), collapse = ", ")
  first_change <- c(TRUE, head(winner_labels, -1L) != tail(winner_labels, -1L))
  last_change <- c(head(winner_labels, -1L) != tail(winner_labels, -1L), TRUE)
  on_boundary <- lapply(knots, best)
  ties <- lengths(on_boundary) > 1L
  cost_result <- data.frame(Site = sites, Fixed_cost = fixed, Variable_cost = variable, Total_cost = cost(volume),
                            Best_at_selected_volume = sites %in% best(volume),
                            Wins_in_an_interval = sites %in% unlist(winners))
  list(costs = cost_result[order(cost_result$Total_cost), ],
       pairs = data.frame(First = sites[first], Second = sites[second], Crossover_volume = crossover,
                          Status = ifelse(parallel, ifelse(fixed[first] == fixed[second], "Identical lines", "Parallel lines"),
                                          ifelse(crossover < 0, "Below zero volume", "Nonnegative crossover"))),
       intervals = data.frame(Lower_volume = knots[first_change], Upper_volume = upper[last_change],
                              Lowest_cost_sites_inside_interval = winner_labels[first_change]),
       ties = data.frame(Volume = knots[ties],
                         Tied_lowest_cost_sites = vapply(on_boundary[ties], paste, character(1), collapse = ", ")),
       max_volume = max(c(volume, knots[first_change], 1)) * 1.2)
}

location_load_distance <- function(origins, candidates, metric) {
  analysis_require(metric %in% c("Rectilinear", "Euclidean"), "Choose rectilinear or Euclidean distance.")
  details <- lapply(seq_len(nrow(candidates)), function(i) {
    distance <- location_distance(candidates$X[i] - origins$X, candidates$Y[i] - origins$Y, metric)
    data.frame(Candidate = candidates$Site[i], Origin = origins$Site, Load = origins$Weight,
               Distance = distance, Weighted_distance = origins$Weight * distance)
  })
  scores <- vapply(details, function(rows) sum(rows$Weighted_distance), numeric(1))
  analysis_require(all(is.finite(scores)), "Load-distance scores exceed the numeric range.")
  ordered <- order(scores)
  list(ranking = data.frame(Candidate = candidates$Site[ordered], Score = scores[ordered],
                            Best = location_close(scores[ordered], min(scores))),
       details = do.call(rbind, details))
}

location_gravity <- function(points) {
  weights <- points$Weight / sum(points$Weight)
  center <- c(X = sum(weights * points$X), Y = sum(weights * points$Y))
  distances_squared <- (points$X - center[1L])^2 + (points$Y - center[2L])^2
  details <- transform(points, WX = Weight * X, WY = Weight * Y,
                       Squared_distance = distances_squared, Weighted_squared_distance = Weight * distances_squared)
  totals <- colSums(details[c("Weight", "WX", "WY", "Weighted_squared_distance")])
  analysis_require(all(is.finite(c(center, totals))), "The gravity calculations exceed the numeric range.")
  list(center = center, totals = totals, details = details)
}

location_weighted_median <- function(points) {
  half <- sum(points$Weight) / 2
  axis_result <- function(coordinates) {
    idx <- order(coordinates)
    rows <- data.frame(Site = points$Site[idx], Coordinate = coordinates[idx], Weight = points$Weight[idx])
    rows$Cumulative_weight <- cumsum(rows$Weight)
    rows$Half_total_weight <- half
    weight <- rows$Weight > 0
    used <- rows[weight, ]
    near_half <- abs(used$Cumulative_weight - half) <= 32 * .Machine$double.eps * half
    first <- which(used$Cumulative_weight > half | near_half)[1L]
    second <- if (near_half[first] && first < nrow(used)) first + 1L else first
    list(range = used$Coordinate[c(first, second)], steps = rows)
  }
  x <- axis_result(points$X)
  y <- axis_result(points$Y)
  point <- c(X = x$range[1L], Y = y$range[1L])
  distance <- location_distance(points$X - point[1L], points$Y - point[2L], "Rectilinear")
  details <- transform(points, Distance = distance, Weighted_distance = Weight * distance)
  cost <- sum(details$Weighted_distance)
  analysis_require(is.finite(cost), "The weighted distance exceeds the numeric range.")
  list(point = point, x = x, y = y, cost = cost, costs = details)
}

location_weiszfeld <- function(points, tolerance, limit) {
  tolerance <- analysis_numbers(tolerance, "Convergence tolerance", minimum = .Machine$double.xmin)
  limit <- analysis_integer(limit, 1, 1000, "Maximum iterations")
  coordinates <- as.matrix(points[c("X", "Y")])
  total <- sum(points$Weight)
  positive <- points$Weight > 0
  weight <- points$Weight / total
  current <- location_gravity(points)$center
  distance <- function(at) location_distance(points$X - at[1L], points$Y - at[2L], "Euclidean")
  iterations <- vector("list", limit)
  calculations <- vector("list", limit)
  status <- "Iteration limit reached."
  convergence <- FALSE
  for (i in seq_len(limit)) {
    d <- distance(current)
    near <- which.min(ifelse(positive, d, Inf))
    point_scale <- max(abs(c(coordinates[near, ], current)), .Machine$double.xmin)
    # Snap numerical matches before applying the coincident-point test.
    if (d[near] <= 16 * .Machine$double.eps * max(point_scale, max(abs(coordinates)))) {
      current <- coordinates[near, ]
      d <- distance(current)
    }
    coincident <- d == 0 & positive
    regular <- d > 0 & positive
    normalized <- numeric(length(d))
    normalized[regular] <- weight[regular] / d[regular]
    g <- normalized * total
    g[coincident] <- NA_real_
    gx <- g * points$X
    gy <- g * points$Y
    blend <- if (any(coincident)) 1 else 0
    optimal_hit <- FALSE
    path <- "Weiszfeld"
    if (any(coincident)) {
      # The noncoincident gradient norm can be canceled by the total coincident weight.
      differences <- sweep(coordinates[regular, , drop = FALSE], 2L, current)
      sum_vector <- colSums(differences * normalized[regular])
      residual <- sqrt(sum(sum_vector^2))
      coincident_weight <- sum(weight[coincident])
      optimal_hit <- residual <= coincident_weight + 32 * .Machine$double.eps
      blend <- if (optimal_hit) 1 else coincident_weight / residual
      path <- if (optimal_hit) "Coincident optimum" else "Modified Weiszfeld"
    }
    target <- current
    if (!optimal_hit) {
      scale <- sum(normalized)
      analysis_require(is.finite(scale) && scale > 0, "The Weiszfeld weights are outside the numeric range.")
      ordinary <- colSums(coordinates * (normalized / scale))
      target <- (1 - blend) * ordinary + blend * current
    }
    before <- sum(points$Weight * d)
    after <- sum(points$Weight * distance(target))
    step <- location_distance(target[1L] - current[1L], target[2L] - current[2L], "Euclidean")
    analysis_require(all(is.finite(c(before, after, step, g[!coincident]))), "The Weiszfeld calculation exceeds the numeric range.")
    iterations[[i]] <- data.frame(Iteration = i, From_x = current[1L], From_y = current[2L],
      To_x = target[1L], To_y = target[2L], Before = before, After = after, Improvement = before - after,
      Step = step, Update = path, Coincident_weight_fraction = sum(weight[coincident]), Coincident_blend = blend, row.names = NULL)
    calculations[[i]] <- data.frame(Site = points$Site, Weight = points$Weight, Distance = d, G = g,
                                     X_times_G = gx, Y_times_G = gy, Coincident = coincident)
    current <- target
    if (optimal_hit || step <= tolerance) {
      convergence <- TRUE
      status <- if (optimal_hit) "Optimality condition met at a facility coordinate." else "Movement tolerance met."
      break
    }
  }
  list(point = current, objective = after, convergence = convergence, status = status,
       trace = do.call(rbind, iterations[seq_len(i)]), calculations = setNames(calculations[seq_len(i)], paste("Iteration", seq_len(i))))
}

location_minimax <- function(points) {
  u <- points$X + points$Y
  v <- -points$X + points$Y
  c1 <- min(u)
  c2 <- max(u)
  c3 <- min(v)
  c4 <- max(v)
  c5 <- max(c2 - c1, c4 - c3)
  radius <- c5 / 2
  u_range <- c(c2 - radius, c1 + radius)
  v_range <- c(c4 - radius, c3 + radius)
  points_on_segment <- cbind(X = (u_range - v_range) / 2, Y = (u_range + v_range) / 2)
  analysis_require(all(is.finite(c(points_on_segment, radius))), "The minimax calculation exceeds the numeric range.")
  list(segment = points_on_segment, radius = radius, transformed = data.frame(points, A_plus_B = u, Minus_A_plus_B = v),
       bounds = data.frame(Bound = paste0("c", 1:5), Value = c(c1, c2, c3, c4, c5)))
}
