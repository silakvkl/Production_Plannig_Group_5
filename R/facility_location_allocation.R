location_contours <- function(points, candidates, levels) {
  median <- location_weighted_median(points)
  levels <- sort(unique(analysis_numbers(levels, "Contour cost levels")))
  analysis_require(length(levels) <= 12L && all(levels >= median$cost),
                   sprintf("Enter at most 12 levels at or above the minimum cost (%.8g).", median$cost))
  point_cost <- function(x, y) sum(points$Weight * (abs(points$X - x) + abs(points$Y - y)))
  alternatives <- if (is.null(candidates)) data.frame(Site = character(), X = numeric(), Y = numeric()) else candidates
  alternatives$Cost <- vapply(seq_len(nrow(alternatives)), function(i) point_cost(alternatives$X[i], alternatives$Y[i]), numeric(1))
  alternatives$Cost_region <- vapply(alternatives$Cost, function(cost) {
    match <- which(location_close(cost, levels))
    if (length(match)) return(paste("On", levels[match[1L]]))
    lower <- levels[levels < cost]
    upper <- levels[levels > cost]
    if (!length(lower)) return(paste("Below", upper[1L]))
    if (!length(upper)) return(paste("Above", tail(lower, 1L)))
    paste("Between", tail(lower, 1L), "and", upper[1L])
  }, character(1))
  pad <- max(1, (max(levels) - median$cost) / sum(points$Weight))
  axis_grid <- function(known, comparison) sort(unique(c(known, comparison, min(known, comparison) - pad, max(known, comparison) + pad)))
  x <- axis_grid(points$X, alternatives$X)
  y <- axis_grid(points$Y, alternatives$Y)
  cost_x <- vapply(x, function(value) sum(points$Weight * abs(points$X - value)), numeric(1))
  cost_y <- vapply(y, function(value) sum(points$Weight * abs(points$Y - value)), numeric(1))
  cost <- outer(cost_x, cost_y, "+")
  analysis_require(all(is.finite(cost)), "Calculated contour costs exceed the numeric range.")
  list(median = median, alternatives = alternatives, x = x, y = y, cost = cost, levels = levels)
}

location_allocate <- function(facilities, customers, rates, count, opening_rule, demand_rule) {
  site <- analysis_labels(facilities$facility, "facility")
  customer <- analysis_labels(customers$customer, "customer")
  analysis_require(length(site) <= 30L && length(customer) <= 50L, "Use up to 30 facilities and 50 customers.")
  capacity <- analysis_numbers(facilities$capacity, "Site capacities")
  fixed_cost <- analysis_numbers(facilities$fixed_cost, "Site opening costs")
  demand <- analysis_numbers(customers$demand, "Customer demand")
  profit <- demand_rule == "Partial sales"
  sales <- if (profit) analysis_numbers(customers$unit_price, "Customer unit prices") else rep(NA_real_, length(customer))
  count <- analysis_integer(count, 1, length(site), "Facility count")
  analysis_require(opening_rule %in% c("Exactly", "At most") && demand_rule %in% c("Full demand", "Partial sales"),
                   "Choose a valid facility count rule and demand policy.")
  facility_idx <- match(trimws(rates$facility), site)
  customer_idx <- match(trimws(rates$customer), customer)
  all_routes <- cbind(facility_idx, customer_idx)
  nf <- length(site)
  nc <- length(customer)
  analysis_require(nrow(all_routes) == nf * nc && all(!is.na(all_routes)) && !anyDuplicated(as.data.frame(all_routes)),
                   "Enter one transport cost for every facility and customer pair.")
  unit_cost <- analysis_numbers(rates$unit_cost, "Transport costs")
  transport <- matrix(NA_real_, nf, nc, dimnames = list(site, customer))
  transport[all_routes] <- unit_cost
  if (!profit && sum(sort(capacity, decreasing = TRUE)[seq_len(count)]) < sum(demand) - 1e-7) {
    return(list(feasible = FALSE, message = "The permitted facilities cannot supply the full demand. Increase the facility count or capacity."))
  }
  flows <- matrix(seq_len(nf * nc) + nf, nf, nc)
  constraints <- matrix(0, nrow = nf + nc + 1L, ncol = nf + nf * nc)
  for (i in seq_len(nf)) {
    constraints[i, i] <- -capacity[i]
    constraints[i, flows[i, ]] <- 1
  }
  for (j in seq_len(nc)) constraints[nf + j, flows[, j]] <- 1
  constraints[nrow(constraints), seq_len(nf)] <- 1
  signs <- c(rep("<=", nf), rep(if (profit) "<=" else "=", nc), if (opening_rule == "Exactly") "=" else "<=")
  margin <- if (profit) sweep(-transport, 2L, sales, "+") else transport
  objective <- c(if (profit) -fixed_cost else fixed_cost, as.vector(margin))
  fit <- lpSolve::lp(if (profit) "max" else "min", objective, constraints, signs,
                    c(rep(0, nf), demand, count), binary.vec = seq_len(nf), timeout = 20L)
  if (fit$status != 0L) {
    message <- if (fit$status == 2L) "No feasible allocation meets the configured requirements." else
      sprintf("The solver did not certify an optimum (status %d).", fit$status)
    return(list(feasible = FALSE, message = message))
  }
  open <- fit$solution[seq_len(nf)] > .5
  shipment <- matrix(fit$solution[-seq_len(nf)], nf, nc, dimnames = dimnames(transport))
  sold <- colSums(shipment)
  delivered <- rowSums(shipment)
  fixed <- sum(fixed_cost[open])
  variable <- sum(transport * shipment)
  revenue <- if (profit) sum(sales * sold) else NA_real_
  value <- if (profit) revenue - fixed - variable else fixed + variable
  tolerance <- 1e-6
  checks <- c(
    Nonnegative_shipments = all(shipment >= -tolerance),
    Facility_capacity = all(delivered <= capacity * open + tolerance),
    Customer_requirement = all(if (profit) sold <= demand + tolerance else abs(sold - demand) <= tolerance),
    Facility_count = if (opening_rule == "Exactly") sum(open) == count else sum(open) <= count,
    Recomputed_objective = location_close(value, fit$objval, tolerance = 1e-7)
  )
  sites <- data.frame(Facility = site, Open = open, Capacity = capacity, Allocated = delivered,
                      Remaining_open_capacity = capacity * open - delivered, Opening_cost = fixed_cost * open)
  orders <- data.frame(Customer = customer, Demand = demand, Allocated = sold, Unfilled_demand = pmax(demand - sold, 0))
  details <- data.frame(Facility = site[facility_idx], Customer = customer[customer_idx],
                        Quantity = shipment[all_routes], Unit_transport_cost = unit_cost,
                        Transport_cost = shipment[all_routes] * unit_cost)
  if (profit) details$Sales_revenue <- details$Quantity * sales[customer_idx]
  list(feasible = all(checks), objective = value, opened = site[open], total = c(Opening = fixed, Transport = variable,
       Cost = fixed + variable, Revenue = revenue, Profit = if (profit) value else NA_real_),
       shipments = shipment, routes = details, sites = sites, customers = orders,
       checks = data.frame(Constraint = names(checks), Passed = unname(checks)),
       message = if (!all(checks)) "Solver output failed the independent allocation checks.")
}
