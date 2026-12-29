aggregate_names <- c(chase = "Chase Strategy", level = "Level Strategy", mixed = "Mixed Plan", lp = "Linear Programming",
                     north_west = "North-West Corner", cheapest_cell = "Cheapest Cell First",
                     optimal = "Optimal Transportation", square_root = "Square-Root Rule")

aggregate_data <- function(rows) {
  analysis_require(nrow(rows) > 0L && nrow(rows) <= 36L, "Use one to 36 planning periods.")
  period <- trimws(rows$period)
  demand <- suppressWarnings(as.numeric(rows$demand))
  days <- suppressWarnings(as.numeric(rows$days))
  analysis_require(all(!is.na(period) & nzchar(period)) && !anyDuplicated(period), "Enter a unique name for each planning period.")
  analysis_require(all(is.finite(demand) & demand >= 0), "Demand must be complete, numeric and nonnegative.")
  analysis_require(all(is.finite(days) & days > 0), "Working days must be complete, numeric and positive.")
  data.frame(Period = period, Demand = demand, Working_days = days)
}

aggregate_productivity <- function(rows) {
  analysis_require(nrow(rows) > 0L, "Enter or import historical productivity data.")
  period <- trimws(rows$period)
  analysis_require(all(!is.na(period) & nzchar(period)) && !anyDuplicated(period), "Enter unique historical period names.")
  values <- lapply(rows[c("units", "workers", "days")], function(value) suppressWarnings(as.numeric(value)))
  analysis_require(all(is.finite(values$units) & values$units >= 0) &&
                     all(is.finite(values$workers) & values$workers > 0) &&
                     all(is.finite(values$days) & values$days > 0),
                   "Historical units must be nonnegative, and workers and working days must be positive.")
  worker_days <- values$workers * values$days
  k <- sum(values$units)/sum(worker_days)
  analysis_require(is.finite(k) && k > 0, "Calculated productivity must be positive.")
  list(k = k, units = sum(values$units), days = sum(worker_days),
       table = data.frame(Period = period, Units = values$units, Workers = values$workers, Days = values$days,
                          Worker_days = worker_days, K = values$units/worker_days))
}

aggregate_defaults <- function() {
  list(workforce = 25, opening = 0, target = 0, k = 1, hire = 100, fire = 180, holding = 2,
       regular = 12, overtime = 18, subcontract = 22, idle = 0, payroll = 0,
       regular_cap = 10000, overtime_cap = 500, subcontract_cap = 500,
       fixed_regular = 500, allow_overtime = FALSE, allow_idle = FALSE, allow_subcontract = FALSE,
       minimum_target = FALSE, integer = FALSE, changes = numeric(), levels = numeric())
}

aggregate_validate_config <- function(p) {
  keys <- c("workforce","opening","target","k","hire","fire","holding","regular","overtime","subcontract",
            "idle","payroll","regular_cap","overtime_cap","subcontract_cap","fixed_regular")
  checked <- vapply(keys, function(key) {
    value <- p[[key]]
    length(value) == 1L && is.finite(value) && value >= 0
  }, logical(1))
  analysis_require(all(checked), paste("Enter nonnegative numeric values for:", paste(keys[!checked], collapse = ", ")))
  analysis_require(p$k > 0, "Productivity K must be positive.")
  p
}

aggregate_net <- function(d, p) {
  result <- cumsum(d$Demand) - p$opening
  result[length(result)] <- tail(result, 1L) + p$target
  result
}

aggregate_plan <- function(d, p, workforce, regular, overtime = 0, subcontract = 0, idle = 0,
                           transportation = FALSE, fixed_capacity = NULL) {
  n <- nrow(d)
  overtime <- rep_len(overtime, n)
  subcontract <- rep_len(subcontract, n)
  idle <- rep_len(idle, n)
  production <- regular + overtime + subcontract
  ending <- p$opening + cumsum(production - d$Demand)
  beginning <- c(p$opening, head(ending, -1L))
  delta <- diff(c(p$workforce, workforce))
  hires <- pmax(delta, 0)
  fires <- pmax(-delta, 0)
  capacity <- if (transportation) fixed_capacity else workforce * d$Working_days * p$k
  regular_limit <- pmin(capacity, p$regular_cap)
  labor <- if (transportation) rep(NA_real_, n) else workforce*d$Working_days*p$payroll
  costs <- data.frame(Hiring = p$hire * hires, Firing = p$fire * fires, Holding = p$holding * pmax(ending, 0),
                      Regular = p$regular * regular, Payroll = labor, Overtime = p$overtime * overtime,
                      Subcontracting = p$subcontract * subcontract,
                      Idle = if (transportation) NA_real_ else idle*p$idle)
  total <- rowSums(costs, na.rm = TRUE)
  tol <- 1e-6
  end_gap <- tail(ending, 1L) - p$target
  active_ot <- if (p$allow_overtime) p$overtime_cap else 0
  active_sub <- if (p$allow_subcontract) p$subcontract_cap else 0
  checks <- c(
    Nonnegative_variables = all(c(regular, overtime, subcontract, idle, workforce) >= -tol, na.rm = TRUE),
    Workforce_balance = transportation || all(abs(c(p$workforce, head(workforce, -1L)) + hires - fires - workforce) <= tol),
    Regular_capacity = all(regular <= regular_limit + tol) &&
      (transportation || all(abs(regular + idle - capacity) <= tol)),
    Idle_allowed = p$allow_idle || all(idle <= tol),
    Overtime_limit = all(overtime <= active_ot + tol),
    Subcontract_limit = all(subcontract <= active_sub + tol),
    Inventory_balance = all(abs(beginning + production - d$Demand - ending) <= tol),
    Demand_fulfilled = all(ending >= -tol),
    Ending_target = if (p$minimum_target) end_gap >= -tol else abs(end_gap) <= tol
  )
  breakdown <- vapply(costs, function(values) if (all(is.na(values))) NA_real_ else sum(values), numeric(1))
  names(costs) <- paste0(names(costs), "_cost")
  net <- aggregate_net(d, p)
  table <- cbind(d, Net_demand = diff(c(0, net)), Beginning_inventory = beginning, Workforce = workforce, Hired = hires, Fired = fires,
                 Regular = regular, Capacity = capacity, Overtime = overtime, Subcontracted = subcontract,
                 Idle_capacity = idle, Production = production, Ending_inventory = ending,
                 Cumulative_net_demand = net, Cumulative_production = cumsum(production),
                 costs, Period_cost = total)
  list(table = table, feasible = all(checks), checks = checks, breakdown = breakdown,
       cost = sum(total), end_gap = end_gap)
}

aggregate_heuristic <- function(d, p, strategy) {
  n <- nrow(d)
  productive <- p$k*d$Working_days
  if (strategy == "chase") {
    opening <- p$opening
    workforce <- numeric(n)
    for (i in seq_len(n)) {
      production <- max(0, d$Demand[i] - opening + if (i == n) p$target else 0)
      workforce[i] <- production/productive[i]
      opening <- opening + production - d$Demand[i]
    }
  } else {
    starts <- if (strategy == "level") 1L else sort(unique(c(1L, p$changes)))
    analysis_require(all(starts %in% seq_len(n)), "Workforce change periods must fall within the horizon.")
    analysis_require(!length(p$levels) || length(p$levels) == length(starts),
                     "Provide one manual workforce level per segment, or leave levels blank.")
    analysis_require(!length(p$levels) || all(is.finite(p$levels) & p$levels >= 0), "Manual workforce levels must be nonnegative.")
    stops <- c(tail(starts, -1L) - 1L, n)
    workforce <- numeric(n)
    opening <- p$opening
    for (j in seq_along(starts)) {
      period <- seq.int(starts[j], stops[j])
      net <- cumsum(d$Demand[period]) - opening
      if (stops[j] == n) net[length(net)] <- tail(net, 1L) + p$target
      level <- if (length(p$levels)) p$levels[j] else max(0, net / cumsum(productive[period]))
      workforce[period] <- level
      opening <- opening + sum(level*productive[period] - d$Demand[period])
    }
  }
  aggregate_plan(d, p, workforce, workforce*productive)
}

aggregate_lp <- function(d, p, fixed = NULL) {
  n <- nrow(d)
  productive <- p$k*d$Working_days
  variable <- matrix(seq_len(8L*n), nrow = n,
                     dimnames = list(NULL, c("W","H","F","R","I","O","S","U")))
  objective <- c(p$payroll*d$Working_days, rep(p$hire,n), rep(p$fire,n), rep(p$regular,n), rep(p$holding,n),
                 rep(p$overtime,n), rep(p$subcontract,n), rep(p$idle,n))
  constraints <- list()
  descriptions <- character()
  periods <- character()
  rhs <- numeric()
  direction <- character()
  add <- function(description, period, indices, coefficients, sign, value) {
    row <- numeric(length(objective))
    row[indices] <- coefficients
    constraints[[length(constraints) + 1L]] <<- row
    descriptions <<- c(descriptions, description)
    periods <<- c(periods, period)
    rhs <<- c(rhs, value)
    direction <<- c(direction, sign)
  }
  for (i in seq_len(n)) {
    w <- variable[i, ]
    period <- d$Period[i]
    add("Workforce balance", period, c(w[c("W","H","F")], if (i > 1) variable[i-1L,"W"]),
        c(1,-1,1, if (i > 1) -1), "=", if (i == 1L) p$workforce else 0)
    add("Inventory balance", period, c(w[c("I","R","O","S")], if (i > 1) variable[i-1L,"I"]),
        c(1,-1,-1,-1, if (i > 1) -1), "=", if (i == 1L) p$opening-d$Demand[i] else -d$Demand[i])
    add("Available regular capacity", period, w[c("R","U","W")], c(1,1,-productive[i]), "=", 0)
    add("Regular production limit", period, w["R"], 1, "<=", p$regular_cap)
    if (!p$allow_idle) add("Idle capacity disabled", period, w["U"], 1, "=", 0)
    add("Overtime limit", period, w["O"], 1, "<=", if (p$allow_overtime) p$overtime_cap else 0)
    add("Subcontract limit", period, w["S"], 1, "<=", if (p$allow_subcontract) p$subcontract_cap else 0)
    if (!is.null(fixed)) add("Fixed rounded workforce", period, w["W"], 1, "=", fixed[i])
  }
  add("Ending inventory target", d$Period[n], variable[n,"I"], 1, if (p$minimum_target) ">=" else "=", p$target)
  constraint_matrix <- do.call(rbind, constraints)
  integer <- if (p$integer && is.null(fixed)) variable[,"W"] else integer()
  fit <- lpSolve::lp("min", objective, constraint_matrix, direction, rhs, int.vec = integer, timeout = 20L)
  if (fit$status != 0) return(list(feasible = FALSE, error = if (fit$status == 2)
    "No feasible LP plan meets the configured capacities and inventory target." else paste("LP solver status", fit$status)))
  values <- matrix(fit$solution, nrow = n, dimnames = dimnames(variable))
  plan <- aggregate_plan(d, p, values[,"W"], values[,"R"], values[,"O"], values[,"S"], values[,"U"])
  lhs <- as.vector(constraint_matrix %*% fit$solution)
  slack <- ifelse(direction == "<=", rhs - lhs, lhs - rhs)
  plan$solver <- list(status = "Optimal", objective = fit$objval, integer = p$integer && is.null(fixed),
                      constraints = length(rhs),
                      bounds = data.frame(Period = periods, Constraint = descriptions, Left_side = lhs,
                        Relation = direction, Right_side = rhs, Slack_or_residual = slack,
                        Binding = abs(slack) <= 1e-6),
                      rates = data.frame(Period = d$Period, matrix(objective, nrow = n, dimnames = dimnames(variable)),
                        check.names = FALSE),
                      decisions = data.frame(Period = d$Period, values, check.names = FALSE))
  plan$checks <- c(plan$checks, Objective = abs(plan$cost - fit$objval) <= max(1e-5, abs(fit$objval)*1e-7))
  plan$feasible <- all(plan$checks)
  plan
}

aggregate_rounded <- function(d, p, original, strategy) {
  if (is.null(original$table) || anyNA(original$table$Workforce)) return(NULL)
  workforce <- ceiling(original$table$Workforce - 1e-7)
  if (strategy == "lp") {
    if (all(abs(workforce-original$table$Workforce) <= 1e-7)) return(original)
    if (p$allow_idle || p$allow_overtime || p$allow_subcontract) {
      solved <- aggregate_lp(d, p, fixed = workforce)
      if (is.null(solved$error)) return(solved)
      relaxed <- aggregate_lp(d, modifyList(p, list(minimum_target = TRUE)), fixed = workforce)
      if (is.null(relaxed$error)) {
        t <- relaxed$table
        plan <- aggregate_plan(d,p,workforce,t$Regular,t$Overtime,t$Subcontracted,t$Idle_capacity)
        plan$rounding_note <- "Fixed whole-workforce optimization met demand after relaxing the ending target to a minimum. Original constraints are checked below."
        return(plan)
      }
      t <- original$table
      capacity <- workforce*d$Working_days*p$k
      regular <- if (p$allow_idle) pmin(capacity,p$regular_cap,t$Regular) else capacity
      plan <- aggregate_plan(d,p,workforce,regular,t$Overtime,t$Subcontracted,
                             if (p$allow_idle) capacity-regular else 0)
      plan$rounding_note <- paste(solved$error, "The comparison shows recalculated regular production and prior supplemental quantities for diagnosis.")
      return(plan)
    }
  }
  aggregate_plan(d, p, workforce, workforce*d$Working_days*p$k)
}
