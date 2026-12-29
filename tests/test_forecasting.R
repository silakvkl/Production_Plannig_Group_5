for (file in c("data_validation","analysis_validation", "forecasting_models", "forecasting_selection", "forecasting_data", "sample_data")) {
  source(file.path("R", paste0(file, ".R")), encoding = "UTF-8")
}
equal <- function(actual, expected, tolerance = 1e-7) {
  stopifnot(isTRUE(all.equal(as.numeric(actual), as.numeric(expected), tolerance = tolerance)))
}
p <- forecast_defaults()
short_preview <- forecast_first_look(data.frame(period = as.character(1:3), demand = c(10, 20, 30)))
equal(short_preview$prediction, 25)
stopifnot(short_preview$method == "moving_average", short_preview$window == 2L, is.null(short_preview$score))
stable_preview <- forecast_first_look(data.frame(period = as.character(1:12), demand = rep(40, 12)))
equal(stable_preview$prediction, 40)
stopifnot(stable_preview$period == "13", grepl("3 usable assessments", stable_preview$score))
wallace <- forecast_example("moving_average")$y
ma <- forecast_fit(wallace, 3, "moving_average", p)
equal(ma$fitted[4], 35/3)
equal(ma$future, rep(16, 3))
p$weights <- c(3,2,1)/6
wma <- forecast_fit(wallace, 2, "weighted_average", p)
equal(wma$fitted[4], 73/6)
equal(wma$future[1], 92/6)
p$initialization <- "Manual"
p$level <- 200
p$slope <- 10
p$alpha <- p$beta <- .1
aircraft <- forecast_example("holt")$y
ses <- forecast_fit(aircraft, 3, "simple_smoothing", p)
equal(ses$fitted[3], 205)
equal(diff(ses$future), c(0,0))
holt <- forecast_fit(aircraft, 2, "holt", p)
equal(holt$fitted[1:2], c(210,218.9))
equal(forecast_metrics(aircraft, holt$fitted)[["MAD"]], mean(abs(aircraft -
  c(210,218.90,232.22,236.14,240.26,247.72,260.81,275.02))), .001)
demo <- forecast_example("quick_seasonal")
p$season <- demo$season
quick <- forecast_fit(demo$y, 5, "quick_seasonal", p)
equal(quick$future, c(16.05,12.15,13.775,17.1,23.05))
p$season <- 4L
decomp <- forecast_fit(forecast_example("decomposition")$y, 4, "decomposition", p)
equal(decomp$steps$Centered_average, c(18.8125,18.8125,18.5,19.125,20,21.125,20.5625,20.5625))
equal(decomp$future, c(12.93,25.35,34.81,24.45), .003)
equal(forecast_center(1:9, 3)[2:8], 2:8)
w <- forecast_example("winters")
p[names(w)[names(w) %in% c("alpha","beta","gamma","level","slope")]] <- w[names(w) %in% c("alpha","beta","gamma","level","slope")]
p$factors <- analysis_number_list(w$factors, "factors")
winters <- forecast_fit(w$y, w$horizon, "winters", p)
equal(winters$steps$Level[1], 24.57071, .001)
equal(winters$future[6], 37.94, .008)
p$variant <- "Additive"
p$factors <- c(-3,1,3,-1)
stopifnot(all(is.finite(forecast_fit(w$y, 2, "winters", p)$future)))
p <- forecast_defaults()
seed <- forecast_seed(seq(12, by = 2, length.out = 20), "holt", p)
equal(c(seed$level, seed$slope, seed$start), c(18,2,4))
equal(forecast_seed(1:24, "winters", p)$start, 8)
set.seed(26)
y <- as.numeric(arima.sim(list(ar = .4, ma = .25), 100))
for (method in forecast_box) {
  p$order <- c(1, if (method == "arima") 1 else 0, 1)
  p$auto_difference <- FALSE
  chosen <- forecast_calibrate(if (method == "arima") cumsum(y) else y, method, p, FALSE)
  obs <- if (method == "arima") cumsum(y) else y
  ans <- forecast_fit(obs, 5, method, chosen$p)
  ref <- stats::arima(obs, order = chosen$p$order, method = "ML")
  equal(ans$coefficients$Estimate, coef(ref))
  ma_terms <- startsWith(ans$coefficients$Term, "ma")
  equal(ans$coefficients$Course_MA_b[ma_terms], -coef(ref)[ma_terms])
  stopifnot(all(is.na(ans$coefficients$Course_MA_b[!ma_terms])))
  equal(ans$future, predict(ref, n.ahead = 5)$pred)
  residuals <- ans$residual[is.finite(ans$residual)]
  q <- forecast_residual_q(residuals, chosen$p$order, 10L)
  ac <- as.numeric(acf(residuals, plot = FALSE, lag.max = q$Lags)$acf)[-1L]
  equal(q$Q, length(residuals) * sum(ac^2))
  equal(q$Degrees_of_freedom, q$Lags - sum(chosen$p$order[c(1, 3)]))
}
lags <- forecast_correlogram(y, 10)
equal(lags$ACF, acf(y, plot = FALSE, lag.max = 10)$acf[-1])
equal(lags$PACF, pacf(y, plot = FALSE, lag.max = 10)$acf)
m <- forecast_metrics(c(0, 5), c(2, 6))
equal(m[c("MAD","MSE","MAPE","MAPE_count")], c(1.5,2.5,20,1))
p <- forecast_defaults()
optimized <- forecast_calibrate(y, "weighted_average", p, TRUE)
equal(sum(optimized$p$weights), 1)
for (method in forecast_smooth) {
  setting <- forecast_calibrate(datasets::AirPassengers, method, p, TRUE)
  stopifnot(is.finite(setting$score), all(unlist(setting$p[c("alpha","beta","gamma")]) >= 0))
}
automatic_box <- forecast_calibrate(y, "arima", p, TRUE)
stopifnot(is.finite(automatic_box$score), automatic_box$criterion == "MAD",
          !"PACF" %in% names(forecast_correlogram(y, 10L, include_pacf = FALSE)))
equal(forecast_fixed_arima_example(1, 0)$Forecast, 78.808)
equal(forecast_fixed_arima_example(1, 2)$Forecast, 77.408)
comparison <- forecast_compare(y, 3, c("moving_average","holt","arima"), p, TRUE)
stopifnot(sum(is.finite(comparison$table$MAD)) == 3, length(unique(comparison$table$Count)) == 1L)
altered <- y
altered[89:100] <- altered[89:100] + 50
altered_comparison <- forecast_compare(altered, 3, c("moving_average","holt","arima"), p, TRUE)
for (method in names(comparison$candidates)) {
  first <- comparison$candidates[[method]]$predictions
  changed <- altered_comparison$candidates[[method]]$predictions
  equal(first$Forecast[first$Origin == 88], changed$Forecast[changed$Origin == 88])
}
check_periods <- function(input, expected) {
  series <- forecast_input(data.frame(period = input, demand = seq_along(input)))
  stopifnot(identical(forecast_periods(series, length(expected)), expected))
}
check_periods(c("2025-11", "2025-12", "2026-01"), c("2026-02", "2026-03"))
check_periods(c("2026-01-01", "2026-02-01", "2026-03-01"), c("2026-04-01", "2026-05-01"))
check_periods(c("2023-11-30", "2023-12-31", "2024-01-31"), c("2024-02-29", "2024-03-31"))
check_periods(c("2025-11-30", "2025-12-30", "2026-01-30"), c("2026-02-28", "2026-03-30"))
check_periods(c("2026-02-23", "2026-03-02", "2026-03-09"), c("2026-03-16", "2026-03-23"))
for (period in list(c("1","1","3"), c("1","3","2"), c("2026-01-01","2026-01-02","2026-02-30"),
                    c("2026-01-01", "2026-02-01", "2026-04-01"))) {
  stopifnot(!is.null(analysis_attempt(function() forecast_input(data.frame(period = period,demand = 1:3)))$error))
}
cat("Forecasting method, optimization, diagnostics, validation and academic benchmark tests passed.\n")

for (key in unname(sample_demand_choices)) {
  sample <- forecast_sample(key)
  series <- forecast_input(data.frame(period = as.character(sample$period), demand = sample$y))
  p <- modifyList(forecast_defaults(), list(season = sample$season))
  for (method in c("moving_average", "holt", if (length(series$y) > 2 * p$season) "winters")) {
    fit <- forecast_fit(series$y, 4L, method, p)
    stopifnot(all(is.finite(fit$future)))
  }
}
