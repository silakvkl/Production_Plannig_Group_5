sample_demand_choices <- c(
  "Monthly Production Demand" = "monthly",
  "Steady Weekly Demand" = "steady",
  "Growing Monthly Demand" = "growth",
  "Seasonal Monthly Demand" = "seasonal"
)

sample_demand_rows <- function(key) {
  period <- format(seq(as.Date("2023-01-01"), by = "month", length.out = 48L), "%Y-%m")
  i <- seq_along(period)
  switch(key,
    monthly = read_dataset("data/examples/monthly_demand.csv", "csv"),
    steady = data.frame(Period = i, Demand = round(240 + 11 * sin(i^2 * .8) + 7 * cos(i * 2.4))),
    growth = data.frame(Period = period, Demand = round(115 + i * 4.5 + 10 * sin(i * 2.07))),
    seasonal = data.frame(Period = period, Demand = round((300 + i * 1.6) * (1 + .22 * sin(i * pi / 6)) + 6 * cos(i * 1.9))),
    stop_data("Choose a sample dataset.")
  )
}
