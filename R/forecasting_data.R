forecast_example <- function(key) {
  wallace <- c(10, 12, 13, 16, 19, 23, 26, 30, 28, 18, 16, 14)
  aircraft <- c(200, 250, 175, 186, 225, 285, 305, 190)
  seasonal <- c(10, 20, 26, 17, 12, 23, 30, 22)
  switch(key,
    moving_average = list(y = wallace, window = 3, horizon = 1),
    weighted_average = list(y = wallace, window = 3, weights = "0.5,0.3333333333,0.1666666667", horizon = 1),
    simple_smoothing = list(y = aircraft, alpha = .1, level = 200, initialization = "Manual", horizon = 1),
    holt = list(y = aircraft, alpha = .1, beta = .1, level = 200, slope = 10, initialization = "Manual", horizon = 4),
    quick_seasonal = list(y = c(16.2,12.2,14.2,17.3,22.5,17.3,11.5,15,17.6,23.5,
                               14.6,13.1,13,16.9,21.9,16.1,11.8,12.9,16.6,24.3), season = 5, horizon = 5),
    decomposition = list(y = seasonal, season = 4, horizon = 4, pad_edges = TRUE),
    winters = list(y = c(16,33,34,26), season = 4, alpha = .2, beta = .1, gamma = .1,
                   initialization = "Manual", level = 23.06, slope = .875, factors = ".59,1.11,1.38,.92", horizon = 6),
    demo = {
      i <- seq_len(72L)
      innovation <- sin(i^2 * 1.17) * 3 + cos(i^2 * .71) * 2
      list(y = 45 + as.numeric(stats::filter(innovation, .45, method = "recursive")),
           season = 4, horizon = 6, p = 1, d = 0, q = 1)
    }
  )
}

forecast_method_choices <- function() {
  groups <- list(
    "Stationary Series" = c("moving_average", "weighted_average", "simple_smoothing", "quick_seasonal"),
    "Trend Series" = "holt",
    "Seasonal Series" = c("decomposition", "winters"),
    "Box–Jenkins Models" = c("ar", "ma", "arma", "arima")
  )
  lapply(groups, function(keys) setNames(keys, forecast_names[keys]))
}

forecast_sample_choices <- function() {
  keys <- c("moving_average", "weighted_average", "simple_smoothing", "holt", "quick_seasonal", "decomposition", "winters")
  list("Synthetic Demand" = c(sample_demand_choices, "Box–Jenkins Demand" = "demo"),
       "Course Examples" = setNames(keys, forecast_names[keys]))
}

forecast_sample <- function(key) {
  if (key %in% sample_demand_choices) {
    rows <- sample_demand_rows(key)
    return(list(period = rows[[1L]], y = rows$Demand, season = if (key == "steady") 4 else 12, horizon = 4))
  }
  forecast_example(key)
}

forecast_input <- function(rows) {
  analysis_require(nrow(rows) >= 3L, "Enter at least three historical observations.")
  period <- trimws(rows$period)
  y <- suppressWarnings(as.numeric(rows$demand))
  analysis_require(all(is.finite(y)), "Fill missing and nonnumeric observations in the input table before running.")
  analysis_require(all(!is.na(period) & nzchar(period)) && !anyDuplicated(period), "Period labels must be present and unique.")
  type <- "labels"
  index <- seq_along(period)
  if (any(grepl("^\\d{4}-\\d{1,2}(?:-\\d{1,2})?$", period, perl = TRUE))) {
    month <- all(grepl("^\\d{4}-\\d{2}$", period))
    analysis_require(month || all(grepl("^\\d{4}-\\d{2}-\\d{2}$", period)),
                     "Use consistent ISO dates (YYYY-MM-DD) or months (YYYY-MM).")
    dates <- if (month) paste0(period, "-01") else period
    parsed <- as.Date(dates, format = "%Y-%m-%d")
    analysis_require(all(!is.na(parsed) & format(parsed, "%Y-%m-%d") == dates), "The series contains invalid dates.")
    month_index <- as.integer(format(parsed, "%Y")) * 12L + as.integer(format(parsed, "%m")) - 1L
    day <- as.integer(format(parsed, "%d"))
    month_end <- forecast_month_end(month_index)
    anchor <- if (all(day == month_end)) 31L else max(day)
    monthly_dates <- all(diff(month_index) > 0L) && all(day == pmin(anchor, month_end))
    type <- if (month) "months" else if (monthly_dates) "calendar_dates" else "dates"
    index <- if (type == "dates") parsed else month_index
  } else if (all(grepl("^[+-]?[0-9]+(?:[.][0-9]+)?$", period, perl = TRUE))) {
    type <- "numeric"
    index <- as.numeric(period)
  }
  analysis_require(all(diff(index) > 0), "Periods must be in strictly increasing chronological order.")
  delta <- as.numeric(diff(index))
  analysis_require(type == "labels" || all(abs(delta - delta[1L]) < 1e-7),
                   "Dated or numbered periods must be equally spaced. Add any missing periods before forecasting.")
  result <- list(period = period, y = y, index = index, step = delta[1L], type = type)
  if (type == "calendar_dates") result$anchor <- anchor
  result
}

forecast_month_label <- function(index) sprintf("%04d-%02d", index %/% 12L, index %% 12L + 1L)

forecast_month_end <- function(index) {
  first_next_month <- as.Date(paste0(forecast_month_label(index + 1L), "-01"))
  as.integer(format(first_next_month - 1L, "%d"))
}

forecast_periods <- function(series, h) {
  offset <- seq_len(h)*series$step
  switch(series$type,
         numeric = as.character(tail(series$index, 1L) + offset),
         dates = as.character(tail(series$index, 1L) + offset),
         months = forecast_month_label(tail(series$index, 1L) + offset),
         calendar_dates = {
           index <- tail(series$index, 1L) + offset
           sprintf("%s-%02d", forecast_month_label(index), pmin(series$anchor, forecast_month_end(index)))
         },
         paste("Future", seq_len(h)))
}

forecast_fixed_arima_example <- function(h, innovation) {
  analysis_require(length(innovation) == 1L && is.finite(innovation), "Enter a finite last innovation.")
  h <- analysis_integer(h, 1, 104, "Forecast horizon")
  level <- 62.44
  difference <- level - 56.74
  trajectory <- data.frame(Step = seq_len(h), Forecast_difference = NA_real_, Forecast = NA_real_)
  for (i in seq_len(h)) {
    difference <- 15 + .24*difference - if (i == 1L) .70*innovation else 0
    level <- level + difference
    trajectory[i,c("Forecast_difference","Forecast")] <- c(difference,level)
  }
  trajectory
}
