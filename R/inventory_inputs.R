inventory_examples <- function(key, distribution = "Discrete") {
  switch(key,
    abc = list(input = list(cutoff_a = 80, cutoff_b = 95),
      rows = data.frame(item_code = c(106,110,115,105,111,104,114,107,101,113,103,108,112,102,109),
                        annual_demand = c(16500,12500,4500,3200,2250,2000,1200,1000,960,875,750,600,600,500,500),
                        unit_cost = 1)),
    eoq = list(input = list(demand = 2400, demand_unit = "year", working_days = 250, order_cost = 50,
      unit_cost = 0, holding_mode = "Direct", holding_cost = 6, holding_rate = 25, lead_time = 2.5, lead_unit = "month")),
    epq = list(input = list(demand = 2500, demand_unit = "year", working_days = 250, production_rate = 10000,
      production_unit = "year", order_cost = 50, unit_cost = 2, holding_mode = "Rate", holding_cost = .60, holding_rate = 30)),
    all_units = list(input = list(demand = 600, demand_unit = "year", working_days = 250, order_cost = 8,
      holding_mode = "Rate", holding_cost = .06, holding_rate = 20),
      rows = data.frame(min_quantity = c(0,500,1000), unit_cost = c(.30,.29,.28))),
    newsvendor = list(input = list(distribution = distribution, unit_cost = .25, selling_price = .75,
      salvage_value = .10, penalty = 0, starting = 0, mean = 11.73, sd = 4.74),
      rows = data.frame(demand = 0:22, probability = c(1,0,0,0,3,1,2,2,4,6,2,5,4,1,5,5,1,3,3,3,0,0,1) / 52))
  )
}

inventory_example_note <- function(key) {
  switch(key,
    abc = "Course annual dollar volumes, Inventory Deterministic Demand, PDF page 51. A nominal unit cost of 1 reproduces the published values. The default cutoffs are 80% and 95%.",
    eoq = "Glove inventory example, Inventory Deterministic Demand, PDF pages 26–28. The course supplies the holding cost directly.",
    epq = "EPROM production lot example, Inventory Deterministic Demand, PDF page 35.",
    all_units = "Trash-bag price tiers, Inventory Deterministic Demand, PDF page 41.",
    newsvendor = "Mac’s newsstand, Inventory Uncertain Demand, PDF pages 15–16 and Nahmias Chapter 5, PDF page 291.")
}

inventory_fields <- function(key) {
  field <- analysis_field
  units <- c(day = "day", week = "week", month = "month", year = "year")
  basic <- list(demand = field("Demand rate per chosen period", "number", 600, 0),
    demand_unit = field("Demand time unit", "choice", "year", choices = units),
    working_days = field("Working days per year", "number", 250, 1))
  holding <- list(holding_mode = field("Holding cost input", "choice", "Direct",
    choices = c("Annual holding cost per unit" = "Direct", "Annual percentage of unit cost" = "Rate")),
    holding_cost = field("Annual holding cost per unit", "number", 6, 0),
    holding_rate = field("Annual holding rate (percent)", "number", 20, 0))
  cost <- list(order_cost = field(if (key == "epq") "Setup cost per production run" else "Ordering cost per order", "number", 50, 0),
               unit_cost = field("Unit purchase or production cost", "number", 24, 0))
  switch(key,
    abc = list(cutoff_a = field("A threshold (%)", "number", 80, 0),
               cutoff_b = field("B threshold (%)", "number", 95, 0)),
    eoq = c(basic, cost, holding, list(lead_time = field("Lead time", "number", .5, 0),
      lead_unit = field("Lead time unit", "choice", "month", choices = units))),
    epq = c(basic, list(production_rate = field("Production rate per chosen period", "number", 10000, 0),
      production_unit = field("Production rate time unit", "choice", "year", choices = units)), cost, holding),
    all_units = c(basic, cost["order_cost"], holding),
    newsvendor = list(distribution = field("Demand distribution", "choice", "Discrete", choices = c("Discrete", "Normal")),
      unit_cost = field("Unit purchase cost", "number", .25, 0),
      selling_price = field("Unit selling price", "number", .75, 0),
      salvage_value = field("Salvage value per unit", "number", .10, 0),
      penalty = field("Lost-customer penalty per unit", "number", 0, 0),
      starting = field("Starting inventory (whole units)", "number", 0, 0),
      mean = field("Mean demand in the selling period", "number", 11.73, 0),
      sd = field("Standard deviation in the selling period", "number", 4.74, 0))
  )
}

inventory_config <- function(rows, key) {
  schema <- inventory_fields(key)
  required <- names(schema)
  if (key %in% c("eoq", "epq", "all_units")) {
    required <- setdiff(required, c("holding_cost", "holding_rate"))
    mode <- as.character(rows$holding_mode)
    required <- c(required, if (identical(mode, "Rate")) "holding_rate" else "holding_cost")
  }
  if (key == "newsvendor" && identical(as.character(rows$distribution), "Discrete")) {
    required <- setdiff(required, c("mean", "sd"))
  }
  analysis_require(nrow(rows) == 1L && all(required %in% names(rows)),
                   paste("Use one policy row with the template columns:", paste(required, collapse = ", ")))
  values <- lapply(schema, function(field) field$value)
  for (key in intersect(names(rows), names(schema))) {
    raw <- trimws(as.character(rows[[key]]))
    field <- schema[[key]]
    if (field$type == "choice") {
      analysis_require(!is.na(raw) && raw %in% field$choices, paste("Invalid choice for", field$label))
      values[[key]] <- raw
    } else if (key %in% required || (!is.na(raw) && nzchar(raw))) {
      values[[key]] <- inventory_value(raw, field$label)
    }
  }
  values
}

inventory_validate_table <- function(rows, key, fields) {
  analysis_require(all(fields %in% names(rows)), paste("Required columns:", paste(fields, collapse = ", ")))
  rows <- as.data.frame(rows[fields], stringsAsFactors = FALSE)
  if (key == "abc") inventory_abc(rows, 80, 95)
  if (key == "all_units") inventory_discount(inventory_examples("all_units")$input, rows)
  if (key == "newsvendor") inventory_newsvendor(inventory_examples("newsvendor")$input, rows)
  rows
}

inventory_validate_config <- function(key, values) {
  if (key %in% c("eoq", "epq")) inventory_annual_lot(values, epq = key == "epq")
  if (key == "all_units") inventory_discount(values, inventory_examples("all_units")$rows)
  if (key == "newsvendor") inventory_newsvendor(values, inventory_examples("newsvendor")$rows)
  invisible(values)
}
