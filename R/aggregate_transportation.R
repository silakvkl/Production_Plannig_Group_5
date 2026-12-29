aggregate_transport_tableau <- function(d, p) {
  n <- nrow(d)
  sources <- data.frame(Period = c(0L, rep(seq_len(n), each = 3)),
                        Type = c("Opening", rep(c("Regular", "Overtime", "Subcontract"), n)),
                        Supply = c(p$opening, rep(c(min(p$fixed_regular, p$regular_cap),
                                                   if (p$allow_overtime) p$overtime_cap else 0,
                                                   if (p$allow_subcontract) p$subcontract_cap else 0), n)),
                        Unit_cost = c(0, rep(c(p$regular, p$overtime, p$subcontract), n)))
  sources$Name <- ifelse(sources$Period == 0L, "Opening inventory",
                         paste(rep(c("",d$Period), c(1L,rep(3L,n))), sources$Type))
  target <- if (p$minimum_target) max(p$target, p$opening - sum(d$Demand)) else p$target
  needs <- c(d$Demand, target)
  surplus <- sum(sources$Supply) - sum(needs)
  shortage <- max(0, -surplus)
  if (surplus > 1e-7) needs <- c(needs, surplus)
  destinations <- c(paste("Demand", d$Period), "Ending inventory", if (surplus > 1e-7) "Unused capacity")
  costs <- matrix(Inf, nrow(sources), length(needs), dimnames = list(sources$Name, destinations))
  for (i in seq_len(nrow(sources))) {
    period <- sources$Period[i]
    start <- max(1L, period)
    j <- seq.int(start, n)
    costs[i, j] <- sources$Unit_cost[i] + p$holding*(j - start)
    costs[i, n+1L] <- sources$Unit_cost[i] + p$holding*(n + 1L - start)
    if (surplus > 1e-7 && period > 0L) costs[i, n+2L] <- 0
  }
  list(sources = sources, demand = setNames(needs, destinations), costs = costs, shortage = shortage)
}

aggregate_transport_solve <- function(layout, method) {
  cost <- layout$costs
  supply <- layout$sources$Supply
  demand <- layout$demand
  allocation <- matrix(0, nrow(cost), ncol(cost), dimnames = dimnames(cost))
  steps <- list()
  candidates <- which(is.finite(cost), arr.ind = TRUE)
  if (method == "optimal") {
    if (layout$shortage > 1e-7) return(list(complete = FALSE, allocation = allocation, reason = "Total capacity is below total requirements."))
    matrix <- rbind(
      outer(seq_len(nrow(cost)), candidates[,"row"], "=="),
      outer(seq_len(ncol(cost)), candidates[,"col"], "==")
    ) * 1
    solved <- lpSolve::lp("min", cost[candidates], matrix, rep("=", nrow(matrix)), c(supply, demand), timeout = 20L)
    if (solved$status != 0) return(list(complete = FALSE, allocation = allocation,
                                       reason = paste("No feasible optimum returned. Solver status", solved$status)))
    allocation[candidates] <- solved$solution
    for (row in which(solved$solution > 1e-7)) {
      i <- candidates[row,"row"]
      j <- candidates[row,"col"]
      qty <- allocation[i,j]
      supply[i] <- supply[i] - qty
      demand[j] <- demand[j] - qty
      steps[[length(steps)+1L]] <- data.frame(Source = rownames(cost)[i], Destination = colnames(cost)[j],
                                             Units = qty, Unit_cost = cost[i,j], Supply_left = supply[i], Demand_left = demand[j])
    }
  } else {
    control <- if (method == "north_west") order(candidates[,"row"], candidates[,"col"]) else
      order(grepl("^Unused capacity$", colnames(cost)[candidates[,"col"]]), cost[candidates],
            candidates[,"col"], candidates[,"row"])
    for (row in control) {
      i <- candidates[row,"row"]
      j <- candidates[row,"col"]
      qty <- min(supply[i], demand[j])
      if (qty <= 1e-7) next
      allocation[i,j] <- qty
      supply[i] <- supply[i] - qty
      demand[j] <- demand[j] - qty
      steps[[length(steps)+1L]] <- data.frame(Source = rownames(cost)[i], Destination = colnames(cost)[j],
                                             Units = qty, Unit_cost = cost[i,j], Supply_left = supply[i], Demand_left = demand[j])
    }
  }
  complete <- all(abs(supply) <= 1e-6) && all(abs(demand) <= 1e-6)
  list(complete = complete, allocation = allocation, steps = do.call(rbind, steps),
       cost = sum(cost[allocation > 0] * allocation[allocation > 0]),
       unmet = data.frame(Destination = names(demand), Units_remaining = unname(demand)),
       reason = if (complete) NULL else "The allocation left demand or source capacity unmatched.")
}

aggregate_transport <- function(d, p, method) {
  layout <- aggregate_transport_tableau(d, p)
  solution <- aggregate_transport_solve(layout, method)
  result <- list(layout = layout, allocation = solution, feasible = FALSE, error = solution$reason)
  if (!solution$complete) return(result)
  n <- nrow(d)
  i <- seq_len(n)
  production <- rowSums(solution$allocation[, seq_len(n+1L), drop = FALSE])
  plan <- aggregate_plan(d, p, rep(NA_real_, n), production[3*i-1L], production[3*i], production[3*i+1L],
                        transportation = TRUE, fixed_capacity = rep(p$fixed_regular,n))
  plan$checks <- c(plan$checks, Tableau_cost = abs(plan$cost - solution$cost) <= max(1e-5, abs(solution$cost)*1e-7))
  plan$feasible <- all(plan$checks)
  c(plan, list(layout = layout, allocation = solution))
}

aggregate_square_root <- function(rows, quantity, whole = FALSE) {
  family <- trimws(rows$family)
  val <- function(key) suppressWarnings(as.numeric(rows[[key]]))
  k <- val("setup")
  usage <- val("usage")
  lower <- val("min")
  upper <- val("max")
  upper[is.na(upper) & (is.na(rows$max) | !nzchar(trimws(rows$max)))] <- Inf
  analysis_require(length(family) > 0L && all(!is.na(family) & nzchar(family)) && !anyDuplicated(family),
                   "Enter a unique name for each product family.")
  analysis_require(all(is.finite(k) & k > 0 & is.finite(usage) & usage > 0),
                   "Setup costs and annual demand must be positive numbers.")
  analysis_require(all(is.finite(lower) & lower >= 0 & !is.na(upper) & upper > 0 & upper >= lower),
                   "Enter valid family lot bounds. Leave an unlimited maximum blank.")
  analysis_require(is.finite(quantity) && quantity > 0 && sum(lower) <= quantity && sum(upper) >= quantity,
                   "Aggregate quantity must be positive and compatible with the family bounds.")
  weight <- sqrt(k*usage)
  allocation <- function(multiplier) pmin(upper, pmax(lower, multiplier*weight))
  if (quantity == sum(lower)) continuous <- lower else {
    scale <- uniroot(function(x) sum(allocation(x))-quantity, c(0, quantity/min(weight)), tol = 1e-12)$root
    continuous <- allocation(scale)
  }
  analysis_require(all(continuous > 0), "A family with positive demand and setup cost needs a positive lot size.")
  rounded <- rep(NA_real_, length(family))
  if (whole) {
    analysis_require(quantity == trunc(quantity), "Whole-unit allocation requires a whole aggregate quantity.")
    min_integer <- pmax(1, ceiling(lower))
    max_integer <- floor(upper)
    analysis_require(all(max_integer >= min_integer) && sum(min_integer) <= quantity && sum(max_integer) >= quantity,
                     "No whole-unit allocation satisfies the family bounds.")
    # Solve the integer resource allocation with a marginal-cost threshold, then resolve ties.
    benefit <- k*usage
    units_at <- function(price) {
      candidates <- floor((1 + sqrt(1+4*benefit/price))/2)
      pmin(max_integer, pmax(min_integer, candidates))
    }
    low <- 0
    high <- max(benefit)
    for (i in seq_len(100L)) {
      midpoint <- (low+high)/2
      if (sum(units_at(midpoint)) > quantity) low <- midpoint else high <- midpoint
    }
    rounded <- units_at(high)
    remainder <- quantity-sum(rounded)
    while (remainder > 0L) {
      marginal <- ifelse(rounded < max_integer, benefit/(rounded*(rounded+1)), -Inf)
      best <- which.max(marginal)
      rounded[best] <- rounded[best]+1
      remainder <- remainder-1
    }
  }
  data.frame(Family = family, Setup_cost = k, Annual_demand = usage, Minimum = lower,
             Maximum = ifelse(is.finite(upper), upper, NA_real_), Square_root_factor = weight,
             Continuous_quantity = continuous, Whole_quantity = rounded,
             Annual_setup_cost = k*usage/continuous,
             Whole_annual_setup_cost = if (whole) k*usage/rounded else NA_real_)
}
