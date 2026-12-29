aggregate_method_choices <- function() {
  groups <- list("Heuristic Plans" = c("chase", "level", "mixed"),
                 "Linear Programming" = "lp",
                 "Transportation" = c("north_west", "cheapest_cell", "optimal"),
                 "Disaggregation" = "square_root")
  lapply(groups, function(keys) setNames(keys, aggregate_names[keys]))
}

aggregate_sample_choices <- list(
  "Synthetic Demand" = c("Steady Demand" = "steady", "Seasonal Peak" = "seasonal", "Increasing Demand" = "growth"),
  "Course Examples" = c("Densepack" = "densepack", "Oldies" = "oldies", "Level 3 Mixed Plan" = "lecture_mixed",
                        "Transportation" = "lecture_transport")
)

aggregate_examples <- function(key) {
  if (key == "densepack") return(list(
    rows = data.frame(period = month.abb[1:6], demand = c(1280,640,900,1200,2000,1400),
                      days = c(20,24,18,26,22,15)),
    historical = data.frame(period = "Historical month", units = 245, workers = 76, days = 22),
    settings = list(workforce = 300, opening = 500, target = 600, k = .14653, hire = 500,
                    fire = 1000, holding = 80, regular = 0, overtime = 0, subcontract = 0,
                    idle = 0, payroll = 0, regular_cap = 10000, fixed_regular = 1500,
                    overtime_cap = 0, subcontract_cap = 0, changes = "5", levels = "",
                    allow_idle = FALSE, allow_overtime = FALSE, allow_subcontract = FALSE, minimum_target = FALSE, integer = FALSE),
    note = "Densepack course example. Original costs cover hires, layoffs and carrying inventory."
  ))
  if (key == "oldies") return(list(
    rows = data.frame(period = paste0("Q",1:4), demand = c(1600,1300,1700,1400), days = 1),
    settings = list(workforce = 1300, opening = 200, target = 100, k = 1, hire = 40, fire = 80,
                    holding = 10, regular = 30, overtime = 45, subcontract = 60, idle = 0, payroll = 0,
                    fixed_regular = 1250, regular_cap = 10000, overtime_cap = 1000, subcontract_cap = 30,
                    allow_idle = FALSE, allow_overtime = TRUE, allow_subcontract = TRUE,
                    changes = "3", levels = "", minimum_target = FALSE, integer = FALSE),
    note = "Oldies lecture exercise. One capacity unit stands for a worker-period. Ending stock is charged explicitly."
  ))
  if (key == "lecture_mixed") return(list(
    rows = data.frame(period = month.abb[1:6], demand = c(300,900,300,400,50,50), days = 1),
    settings = modifyList(aggregate_defaults(), list(workforce = 20, k = 50, hire = 0, fire = 3000,
      holding = 10, regular = 0, payroll = 1750, overtime = 0, subcontract = 0,
      changes = "3,5", levels = "", allow_idle = FALSE, allow_overtime = FALSE, allow_subcontract = FALSE)),
    note = "Level 3 lecture example. Workforce changes at periods 3 and 5. The holding charges shown in the lecture are included in the total."
  ))
  if (key == "lecture_transport") return(list(
    rows = data.frame(period = paste("Year",1:3), demand = c(1500,2200,1300), days = 1),
    settings = modifyList(aggregate_defaults(), list(workforce = 0, opening = 200, k = 1, hire = 0, fire = 0,
      holding = 4, regular = 80, overtime = 100, subcontract = 140, fixed_regular = 1200,
      overtime_cap = 80, subcontract_cap = 500, allow_overtime = TRUE, allow_subcontract = TRUE,
      changes = "", levels = "")),
    note = "Lecture transportation example using the stated unit costs and chronological supply. Later production cannot serve earlier demand."
  ))
  demand <- switch(key, steady = c(400, 420, 390, 410, 400, 400),
                   seasonal = c(380, 440, 620, 710, 490, 420),
                   growth = c(300, 360, 405, 475, 520, 575),
                   stop_data("Choose a planning sample."))
  list(rows = data.frame(period = month.abb[1:6], demand = demand, days = c(20, 21, 19, 22, 20, 21)),
       settings = modifyList(aggregate_defaults(), list(workforce = 22, regular_cap = 900, fixed_regular = 450,
         overtime_cap = 220, subcontract_cap = 150, allow_overtime = TRUE, allow_idle = TRUE,
         allow_subcontract = TRUE, changes = "3,5", levels = "")),
       note = "Synthetic demand and plant data loaded. Review the planning periods and costs before running.")
}

aggregate_default_families <- function() {
  data.frame(family = c("Family A","Family B","Family C"), setup = c(100,200,160),
             usage = c(900,450,300), min = c(0,0,0), max = c("","",""))
}

aggregate_label_plan <- function(d, p, method) {
  if (method == "lp") return(aggregate_lp(d, p))
  if (method %in% c("chase", "level", "mixed")) return(aggregate_heuristic(d, p, method))
  aggregate_transport(d, p, method)
}

aggregate_first_look <- function(rows, horizon = 0L) {
  limit <- analysis_integer(horizon, 0L, nrow(rows), "Planning horizon")
  data <- aggregate_data(if (limit > 0L) head(rows, limit) else rows)
  load <- range(data$Demand / data$Working_days)
  analysis_require(all(is.finite(load)), "Demand per working day must be finite.")
  method <- if (isTRUE(all.equal(load[1L], load[2L]))) "level" else "chase"
  list(method = method, load = load)
}

aggregate_first_look_ui <- function(value, next_step = NULL) {
  if (!is.null(value$error)) return(p(value$error))
  description <- if (value$method == "level") "Demand per working day is constant across the selected periods."
  else "Demand per working day varies across the selected periods. Use Chase to see the workforce needed to follow it."
  tagList(
    p(tags$strong(aggregate_names[[value$method]]), "is a starting point.", description),
    p(sprintf("Demand per working day ranges from %.5g to %.5g units. Review productivity, costs and capacity, then choose Compare methods and run planning to rank feasible workforce plans.",
              value$load[1L], value$load[2L])),
    next_step)
}

aggregate_candidate <- function(d, p, method, manual = FALSE) {
  analysis_attempt(function() {
    if (!manual && method %in% c("level","mixed")) p$levels <- numeric()
    plan <- aggregate_label_plan(d, p, method)
    if (is.null(plan$error) && !is.null(plan$table)) plan$rounded <- aggregate_rounded(d, p, plan, method)
    plan
  })
}

aggregate_strategy_comparison <- function(plans) {
  summary <- function(method, plan) {
    t <- plan$table
    b <- plan$breakdown
    feasible <- isTRUE(plan$feasible)
    transport <- method %in% c("north_west","cheapest_cell","optimal")
    clean <- function(f, column) if (is.null(t) || all(is.na(t[[column]]))) NA_real_ else f(t[[column]])
    status <- if (!is.null(plan$error)) plan$error else if (feasible) "Feasible" else
      paste("Constraint failures:", paste(names(plan$checks)[!plan$checks], collapse = ", "))
    breakdown <- setNames(rep(NA_real_,8), c("Hiring","Firing","Holding","Regular","Payroll","Overtime","Subcontracting","Idle"))
    if (!is.null(b)) breakdown[names(b)] <- b
    data.frame(Strategy = aggregate_names[[method]], ID = method, Model_scope = if (transport) "Fixed production capacities" else "Workforce planning",
               as.list(breakdown), Total_cost = if (is.null(plan$cost)) NA_real_ else plan$cost,
               Average_workforce = clean(mean,"Workforce"), Peak_workforce = clean(max,"Workforce"),
               Hires = clean(sum,"Hired"), Layoffs = clean(sum,"Fired"),
               Ending_inventory = if (is.null(t)) NA_real_ else tail(t$Ending_inventory,1L),
               Comparable = !transport, Feasible = feasible, Status = status, check.names = FALSE)
  }
  table <- do.call(rbind, Map(summary, names(plans), plans))
  table <- table[order(!table$Feasible, table$Total_cost, na.last = TRUE), , drop = FALSE]
  eligible <- which(table$Comparable & table$Feasible & is.finite(table$Total_cost))
  table$Recommendation <- ""
  if (length(eligible)) table$Recommendation[eligible[1L]] <- "Lowest evaluated feasible workforce cost"
  transport_optimum <- table$Total_cost[table$ID == "optimal" & table$Feasible]
  if (length(transport_optimum)) {
    table$Transportation_optimality_gap <- ifelse(!table$Comparable & table$Feasible,
                                                  pmax(0,table$Total_cost-transport_optimum),NA_real_)
  }
  list(table = table, winner = if (length(eligible)) table$ID[eligible[1L]] else NA_character_)
}
