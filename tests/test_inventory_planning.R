for (name in c("data_validation", "analysis_validation", "analysis_tables", "analysis_workspace",
               "inventory_models", "inventory_inputs", "inventory_results")) {
  source(file.path("R", paste0(name, ".R")), encoding = "UTF-8")
}
equal <- function(actual, expected, tolerance = 1e-7) {
  stopifnot(isTRUE(all.equal(as.numeric(actual), as.numeric(expected), tolerance = tolerance)))
}
error <- function(action) stopifnot(!is.null(analysis_attempt(action)$error))
sample <- inventory_examples
abc <- inventory_abc(sample("abc")$rows, 80, 95)
equal(abc$total, 47935)
equal(abc$summary$Items, c(4,6,5))
stopifnot(abc$items$Class[abc$items$Item_code == "111"] == "B",
          abc$items$Class[abc$items$Item_code == "103"] == "C")
lecture_abc <- inventory_abc(sample("abc")$rows, abc$items$Cumulative_percent[2L], abc$items$Cumulative_percent[6L])
equal(lecture_abc$summary$Items, c(2,4,9))
leading_zero <- inventory_abc(data.frame(item_code = c("001","002"), annual_demand = c(4,1), unit_cost = 1), 80, 95)
stopifnot(identical(leading_zero$items$Item_code, c("001","002")))
error(function() inventory_abc(sample("abc")$rows, 95, 80))

input <- sample("eoq")$input
eoq <- inventory_annual_lot(input)
equal(c(eoq$quantity,eoq$reorder,eoq$physical,eoq$pipeline,eoq$total_cost), c(200,500,100,2,1200))
equal(eoq$cycle, 1/12)
short <- inventory_annual_lot(modifyList(input, list(lead_time = .5)))
equal(c(short$reorder, short$physical, short$pipeline), c(100,100,0))
exact <- inventory_annual_lot(modifyList(input, list(lead_time = 2)))
equal(c(exact$reorder, exact$physical, exact$pipeline), c(400,0,2))
equal(head(inventory_eoq_points(exact, 3)$stock, 3), c(0,0,200))
working <- inventory_annual_lot(modifyList(input, list(demand = 9.6, demand_unit = "day", lead_time = 1, lead_unit = "week")))
equal(working$demand, 2400)
equal(working$lead, 1/52)
rounded <- inventory_annual_lot(modifyList(input, list(lead_time = 2.501)))
equal(c(rounded$reorder, rounded$physical, rounded$holding_cost), c(501,101,604.8))
pencils <- inventory_annual_lot(modifyList(input, list(demand = 936, order_cost = 45, holding_cost = 15, lead_time = 0)))
equal(c(pencils$quantity, pencils$total_cost), c(75,1124.10))
error(function() inventory_annual_lot(modifyList(input, list(demand_unit = "hour"))))

input <- sample("epq")$input
epq <- inventory_annual_lot(input, TRUE)
equal(c(epq$raw, epq$quantity, epq$maximum, epq$uptime, epq$downtime),
      c(sqrt(250000/.45),746,559.5,.0746,.2238))
equal(epq$total_cost, 2500*50/746 + .6*559.5/2)
daily <- inventory_annual_lot(modifyList(input, list(production_rate = 40, production_unit = "day")), TRUE)
equal(daily$quantity, 746)
error(function() inventory_annual_lot(modifyList(input, list(production_rate = 2500)), TRUE))

discount <- sample("all_units")
prices <- inventory_discount(discount$input, discount$rows)
equal(prices$table$Order_candidate, c(400,500,1000))
equal(prices$table$Annual_total, c(204,198.1,200.8))
stopifnot(prices$winner == 2L)
tight <- inventory_discount(discount$input, data.frame(min_quantity = c(1,100), unit_cost = c(.3,.29)))
stopifnot(tight$table$Order_candidate[1L] == 99L, all(tight$table$Order_candidate < tight$table$Upper_bound_exclusive))
error(function() inventory_discount(discount$input, data.frame(min_quantity = c(0,100,99), unit_cost = c(.3,.29,.28))))

mac <- sample("newsvendor")
equal(sum(mac$rows$probability), 1)
discrete <- inventory_newsvendor(mac$input, mac$rows)
equal(c(discrete$target, discrete$amount, discrete$ratio), c(15,15,10/13))
equal(discrete$distribution$Cumulative_probability[discrete$distribution$Demand == 15], 41/52)
after <- inventory_newsvendor(modifyList(mac$input, list(starting = 6)), mac$rows)
equal(c(after$amount, after$available), c(9,15))
surplus <- inventory_newsvendor(modifyList(mac$input, list(starting = 20)), mac$rows)
equal(c(surplus$amount, surplus$available), c(0,20))
normal <- inventory_newsvendor(sample("newsvendor", "Normal")$input)
equal(c(normal$raw, normal$amount), c(stats::qnorm(10/13, 11.73, 4.74),16))
equal(normal$total, normal$expected_overage_cost + normal$expected_underage_cost)
error(function() inventory_newsvendor(mac$input, transform(mac$rows, probability = probability * .99)))
error(function() inventory_newsvendor(modifyList(mac$input, list(salvage_value = 1)), mac$rows))

templates <- list(eoq = "inventory_eoq.csv", epq = "inventory_epq.csv", all_units = "inventory_discount_policy.csv",
                  newsvendor = "inventory_newsvendor_policy.csv")
for (key in names(templates)) {
  template <- read_dataset(file.path("data", "templates", templates[[key]]), "csv")
  inventory_validate_config(key, inventory_config(template, key))
}
for (key in c("abc","eoq","epq","all_units","newsvendor")) {
  example <- sample(key)
  output <- inventory_result(key, example$input, example$rows)
  temp <- tempfile(fileext = ".pdf")
  grDevices::pdf(temp)
  inventory_plot(key, output)
  grDevices::dev.off()
  unlink(temp)
  stopifnot(nzchar(inventory_plot_value(key, output, 2)))
}
cat("Inventory Planning course examples, conversions, rounding, input validation, templates and interactive plot calculations passed.\n")
