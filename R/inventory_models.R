inventory_value <- function(x, label, lower = 0, positive = FALSE) {
  x <- suppressWarnings(as.numeric(x))
  analysis_require(length(x) == 1L && is.finite(x) && x >= lower && (!positive || x > 0),
                   sprintf("%s must be a finite %s number.", label, if (positive) "positive" else "nonnegative"))
  x
}

inventory_time <- function(unit, days) {
  days <- analysis_integer(suppressWarnings(as.numeric(days)), 1, 366, "Working days per year")
  frequency <- c(day = days, week = 52, month = 12, year = 1)
  analysis_require(length(unit) == 1L && !is.na(unit) && unit %in% names(frequency),
                   "Use day, week, month or year for the time unit.")
  unname(frequency[unit])
}

inventory_holding <- function(mode, holding, rate, cost) {
  analysis_require(mode %in% c("Direct", "Rate"), "Choose a holding cost entry method.")
  if (mode == "Direct") inventory_value(holding, "Annual holding cost", positive = TRUE) else
    inventory_value(rate, "Annual holding percentage", positive = TRUE) / 100 *
      inventory_value(cost, "Unit cost", positive = TRUE)
}

inventory_ceiling <- function(x) {
  whole <- round(x)
  ceiling(ifelse(whole > 0 & abs(x - whole) <= 8 * .Machine$double.eps * pmax(1, abs(x)), whole, x))
}

inventory_abc <- function(items, cutoff_a, cutoff_b) {
  cutoff_a <- inventory_value(cutoff_a, "A threshold", positive = TRUE)
  cutoff_b <- inventory_value(cutoff_b, "B threshold", positive = TRUE)
  analysis_require(cutoff_a < cutoff_b && cutoff_b < 100, "Use increasing ABC thresholds strictly between 0 and 100 percent.")
  labels <- analysis_labels(items$item_code, "item")
  demand <- analysis_numbers(items$annual_demand, "Annual demand")
  price <- analysis_numbers(items$unit_cost, "Unit cost")
  dollars <- demand * price
  total <- sum(dollars)
  analysis_require(is.finite(total) && total > 0, "Annual dollar volume must have a positive finite total.")
  order <- order(-dollars, seq_along(dollars))
  share <- dollars[order] / total * 100
  cum <- cumsum(share)
  cum[length(cum)] <- 100
  class <- ifelse(cum <= cutoff_a + 1e-10, "A", ifelse(cum <= cutoff_b + 1e-10, "B", "C"))
  result <- data.frame(Item_code = labels[order], Annual_demand = demand[order], Unit_cost = price[order],
                       Annual_dollar_volume = dollars[order], Percent_of_total = share, Cumulative_percent = cum,
                       Class = class, stringsAsFactors = FALSE)
  summary <- data.frame(Class = c("A", "B", "C"))
  summary$Items <- vapply(summary$Class, function(key) sum(class == key), integer(1))
  summary$Annual_dollar_volume <- vapply(summary$Class, function(key) sum(result$Annual_dollar_volume[class == key]), numeric(1))
  summary$Percent_of_total <- 100 * summary$Annual_dollar_volume / total
  list(items = result, summary = summary, total = total, cutoffs = c(cutoff_a, cutoff_b))
}

inventory_annual_lot <- function(input, epq = FALSE) {
  frequency <- inventory_time(input$demand_unit, input$working_days)
  demand <- inventory_value(input$demand, "Demand rate", positive = TRUE) * frequency
  order_cost <- inventory_value(input$order_cost, if (epq) "Setup cost" else "Ordering cost", positive = TRUE)
  cost <- inventory_value(input$unit_cost, "Unit cost")
  holding <- inventory_holding(input$holding_mode, input$holding_cost, input$holding_rate, cost)
  production <- if (epq) inventory_value(input$production_rate, "Production rate", positive = TRUE) *
    inventory_time(input$production_unit, input$working_days) else Inf
  analysis_require(is.finite(demand) && is.finite(holding) && holding > 0 && (!epq || (is.finite(production) && production > demand)),
                   "Use finite positive annual demand and holding cost, with production faster than demand for EPQ.")
  fraction <- 1 - demand / production
  raw <- sqrt(2 * demand * order_cost / (holding * fraction))
  analysis_require(is.finite(raw) && raw > 0, "The calculated lot size is outside the numeric range.")
  quantity <- max(1, inventory_ceiling(raw))
  cycle <- quantity / demand
  maximum <- quantity * fraction
  ordering <- demand * order_cost / quantity
  base <- list(demand = demand, order_cost = order_cost, cost = cost, holding = holding, production = production,
               fraction = fraction, raw = raw, quantity = quantity, cycle = cycle, maximum = maximum,
               orders = demand / quantity, ordering = ordering, days = as.numeric(input$working_days),
               frequency = frequency, holding_mode = input$holding_mode)
  if (epq) {
    base$uptime <- quantity / production
    base$downtime <- cycle - base$uptime
    base$holding_cost <- holding * maximum / 2
    base$total_cost <- ordering + base$holding_cost
    analysis_require(all(is.finite(c(base$total_cost, base$orders, base$cycle))), "EPQ policy costs exceed the numeric range.")
    return(base)
  }
  base$lead <- inventory_value(input$lead_time, "Lead time") / inventory_time(input$lead_unit, input$working_days)
  base$raw_reorder <- demand * base$lead
  analysis_require(is.finite(base$raw_reorder) && is.finite(cycle) && cycle > 0,
                   "The lead-time demand or cycle length exceeds the numeric range.")
  base$reorder <- inventory_ceiling(base$raw_reorder)
  base$buffer <- max(0, base$reorder - base$raw_reorder)
  cycles <- base$raw_reorder / quantity
  whole <- round(cycles)
  on_boundary <- abs(cycles - whole) <= 8 * .Machine$double.eps * max(1, abs(cycles))
  base$pipeline <- if (on_boundary) whole else floor(cycles)
  base$physical <- if (on_boundary) base$buffer else base$reorder - base$pipeline * quantity
  base$receipt_offset <- if (on_boundary) 0 else (cycles - base$pipeline) * cycle
  base$receipt_at_order <- on_boundary
  base$holding_cost <- holding * (quantity / 2 + base$buffer)
  base$total_cost <- ordering + base$holding_cost
  analysis_require(all(is.finite(c(base$total_cost, base$reorder, base$cycle, base$orders))),
                   "EOQ policy costs or inventory thresholds exceed the numeric range.")
  base
}

inventory_discount <- function(input, breaks) {
  demand <- inventory_value(input$demand, "Demand rate", positive = TRUE) *
    inventory_time(input$demand_unit, input$working_days)
  setup <- inventory_value(input$order_cost, "Ordering cost", positive = TRUE)
  lower <- analysis_numbers(breaks$min_quantity, "Price breaks", whole = TRUE)
  price <- analysis_numbers(breaks$unit_cost, "Unit prices", minimum = .Machine$double.xmin)
  analysis_require(lower[1L] %in% c(0, 1) && all(diff(lower) > 0) && all(diff(price) < 0),
                   "Start at quantity 0 or 1, with strictly increasing whole-number breaks and decreasing positive prices.")
  upper_limit <- c(lower[-1L], Inf)
  lower_policy <- pmax(1, lower)
  upper_policy <- upper_limit - 1
  analysis_require(all(lower_policy <= upper_policy), "Every price tier must allow at least one positive whole order quantity.")
  holding <- vapply(price, function(cost) inventory_holding(input$holding_mode, input$holding_cost,
                                                             input$holding_rate, cost), numeric(1))
  raw <- sqrt(2 * demand * setup / holding)
  quantity <- pmin(upper_policy, pmax(lower_policy, inventory_ceiling(raw)))
  ordering <- setup * demand / quantity
  carry <- holding * quantity / 2
  purchase <- price * demand
  total <- ordering + carry + purchase
  analysis_require(all(is.finite(c(raw, total))) && all(raw > 0),
                   "The calculated tier quantities or costs exceed the numeric range.")
  winner <- which.min(total)
  table <- data.frame(Minimum_quantity = lower, Upper_bound_exclusive = upper_limit,
    Unit_price = price, Holding_per_unit_year = holding, Raw_EOQ = raw,
    EOQ_within_price_range = raw >= lower & raw < upper_limit, Order_candidate = quantity,
    Annual_ordering = ordering, Annual_holding = carry, Annual_purchase = purchase, Annual_total = total,
    Selected = seq_along(lower) == winner)
  list(table = table, winner = winner, demand = demand, setup = setup)
}

inventory_newsvendor <- function(input, rows = NULL) {
  demand_type <- input$distribution
  analysis_require(demand_type %in% c("Discrete", "Normal"), "Choose a demand distribution.")
  cost <- inventory_value(input$unit_cost, "Unit purchase cost", positive = TRUE)
  selling <- inventory_value(input$selling_price, "Selling price", positive = TRUE)
  salvage <- inventory_value(input$salvage_value, "Salvage value")
  penalty <- inventory_value(input$penalty, "Lost-customer penalty")
  starting <- inventory_value(input$starting, "Starting inventory")
  analysis_require(starting == floor(starting), "Starting inventory must be a whole number of units.")
  analysis_require(salvage < cost && cost < selling, "Use salvage value below purchase cost and selling price above purchase cost.")
  over <- cost - salvage
  under <- selling - cost + penalty
  ratio <- under / (under + over)
  analysis_require(is.finite(ratio) && ratio > 0 && ratio < 1, "The critical ratio is outside the usable numeric range.")
  distribution <- NULL
  mean <- sd <- NA_real_
  if (demand_type == "Discrete") {
    demand <- analysis_numbers(rows$demand, "Discrete demand")
    prob <- analysis_numbers(rows$probability, "Demand probabilities")
    analysis_require(!anyDuplicated(demand) && all(prob <= 1) && abs(sum(prob) - 1) <= 1e-8,
                     "Use unique demands and probabilities from 0 to 1 that add up to 1.")
    i <- order(demand)
    demand <- demand[i]
    prob <- prob[i] / sum(prob)
    cumulative <- cumsum(prob)
    cumulative[length(cumulative)] <- 1
    distribution <- data.frame(Demand = demand, Probability = prob, Cumulative_probability = cumulative)
    raw <- demand[which(cumulative >= ratio)[1L]]
  } else {
    mean <- inventory_value(input$mean, "Mean demand")
    sd <- inventory_value(input$sd, "Demand standard deviation", positive = TRUE)
    raw <- max(0, stats::qnorm(ratio, mean, sd))
  }
  target <- inventory_ceiling(raw)
  amount <- max(0, target - starting)
  available <- starting + amount
  if (demand_type == "Discrete") {
    leftovers <- pmax(available - demand, 0)
    shortages <- pmax(demand - available, 0)
    expected_left <- sum(leftovers * prob)
    expected_short <- sum(shortages * prob)
    distribution$Leftover_units <- leftovers
    distribution$Shortage_units <- shortages
    distribution$Weighted_mismatch_cost <- prob * (over * leftovers + under * shortages)
  } else {
    z <- (available - mean) / sd
    expected_left <- (available - mean) * stats::pnorm(z) + sd * stats::dnorm(z)
    expected_short <- (mean - available) * stats::pnorm(z, lower.tail = FALSE) + sd * stats::dnorm(z)
  }
  total <- expected_left * over + expected_short * under
  analysis_require(all(is.finite(c(raw, total))), "The calculated stock target or expected cost exceeds the numeric range.")
  list(over = over, under = under, ratio = ratio, raw = raw, target = target, amount = amount,
       available = available, starting = starting, mean = mean, sd = sd, distribution = distribution,
       leftover = expected_left, shortage = expected_short, total = total,
       expected_overage_cost = expected_left * over, expected_underage_cost = expected_short * under,
       purchase = cost, selling = selling, salvage = salvage, penalty = penalty)
}
