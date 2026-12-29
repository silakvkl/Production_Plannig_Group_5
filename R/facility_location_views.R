location_fields <- function(key) {
  field <- analysis_field
  coordinates <- field("Weighted points (CSV)")
  candidates <- field("Candidate coordinates (CSV)")
  optional_candidates <- field("Candidate coordinates (CSV, optional)")
  switch(key,
    factor_rating = list(ratings = field("Factor weights and candidate scores (CSV)")),
    break_even = list(sites = field("Site fixed and variable costs (CSV)"), volume = field("Annual production volume", "number", 2000, 0)),
    distance_measures = list(from_x = field("First point X", "number", 0), from_y = field("First point Y", "number", 0),
                            to_x = field("Second point X", "number", 0), to_y = field("Second point Y", "number", 0)),
    load_distance = list(points = coordinates, candidates = candidates,
                         metric = field("Distance metric", "choice", "Rectilinear", choices = c("Rectilinear", "Euclidean"))),
    gravity = list(points = coordinates),
    rectilinear = list(points = coordinates),
    euclidean = list(points = coordinates, tolerance = field("Movement tolerance", "number", .000001, 0),
                     max_iterations = field("Maximum iterations", "number", 300, 1)),
    minimax = list(points = field("Existing facilities (CSV)")),
    squared_gravity = list(points = coordinates),
    contours = list(points = coordinates, candidates = optional_candidates, levels = field("Cost levels, comma separated", "text")),
    allocation = list(facilities = field("Facility capacities and opening costs (CSV)"),
      customers = field("Customer demands and unit selling prices (CSV)"), costs = field("Facility-to-customer transport rates (CSV)"),
      count = field("Number of facilities", "number", 1, 1),
      opening_rule = field("Facility count constraint", "choice", "Exactly", choices = c("Exactly", "At most")),
      demand_rule = field("Demand policy", "choice", "Full demand",
        choices = c("Meet full demand and minimize cost" = "Full demand", "Allow partial sales and maximize profit" = "Partial sales")))
  )
}

location_help <- function(key) {
  switch(key,
    factor_rating = "Use factor,weight and one score column per candidate. Enter weights on a total of 1 or 100. Changes refresh the weighted scores and ranking automatically.",
    break_even = "Use site,fixed_cost,variable_cost. Each line adds annual fixed cost to variable cost times volume. Crossovers and lowest-cost intervals start at nonnegative volume.",
    distance_measures = "Compare straight-line distance, horizontal plus vertical travel, and the longer axis movement. The metrics correspond to direct routes, grid travel and simultaneous axis movement.",
    load_distance = "Use site,x,y,weight for origins and site,x,y for candidates. Each candidate receives the sum of the loads multiplied by the chosen distance.",
    gravity = "Use site,x,y,weight. The center uses weighted coordinate sums divided by the total load.",
    rectilinear = "Use site,x,y,weight. Sort each axis and locate half the total weight to find a minimizing coordinate or interval.",
    euclidean = "Use site,x,y,weight. Weiszfeld starts at the gravity center and uses each weight divided by its current Euclidean distance. A coincident iterate uses an optimality check and, if needed, a modified update.",
    minimax = "Use site,x,y. The transformed coordinates a+b and −a+b identify the smallest worst-case rectilinear distance and any optimal segment.",
    squared_gravity = "Use site,x,y,weight. The weighted mean minimizes the sum of weighted squared straight-line distances.",
    contours = "Use site,x,y,weight for origins and optionally site,x,y for alternatives. Each contour joins sites with identical total weighted rectilinear cost.",
    allocation = "Use facility,capacity,fixed_cost and customer,demand,unit_price. Enter one facility,customer,unit_cost row per route. The full-demand model minimizes opening and transport costs. Partial sales uses customer demand caps and maximizes revenue minus those costs."
  )
}

location_plot_points <- function(points, marker = NULL, candidates = NULL, segment = NULL, path = NULL, ranges = NULL) {
  x <- c(points$X, marker[1L], candidates$X, segment[, 1L], path[, 1L], ranges$x)
  y <- c(points$Y, marker[2L], candidates$Y, segment[, 2L], path[, 2L], ranges$y)
  plot(points$X, points$Y, asp = 1, type = "n", xlim = range(x, na.rm = TRUE), ylim = range(y, na.rm = TRUE),
       xlab = "X coordinate", ylab = "Y coordinate")
  grid(col = "grey90")
  if (!is.null(ranges)) rect(ranges$x[1L], ranges$y[1L], ranges$x[2L], ranges$y[2L],
                            col = "#bfe9df", border = "#0a625a", lwd = 2)
  if (!is.null(path)) lines(path, type = "o", pch = 1, col = "#215880", lwd = 1)
  if (!is.null(segment)) lines(segment, type = "o", pch = 17, col = "#0a625a", lwd = 2)
  points(points$X, points$Y, pch = 19, col = "grey25")
  if (nrow(points) <= 16L) text(points$X, points$Y, labels = points$Site, pos = 3, cex = .7, xpd = NA)
  if (!is.null(candidates)) {
    points(candidates$X, candidates$Y, pch = 4, col = "#215880")
    if (nrow(candidates) <= 16L) text(candidates$X, candidates$Y, labels = candidates$Site, pos = 1, cex = .7, xpd = NA)
  }
  if (!is.null(marker)) points(marker[1L], marker[2L], pch = 18, cex = 1.6, col = "#0a625a")
}

location_bar_plot <- function(value, labels, color, axis_label) {
  par(mar = c(4, 8, 1, 1))
  barplot(rev(value), names.arg = rev(abbreviate(labels, minlength = 15, strict = TRUE)),
          col = rev(color), border = NA, horiz = TRUE, las = 1, cex.names = .8, xlab = axis_label)
}

location_result <- function(key, input) {
  rows <- function(field, columns = NULL) analysis_read_csv_text(input[[field]], columns)
  point_input <- function(field = "points", weighted = TRUE) {
    columns <- c("site", "x", "y", if (weighted) "weight")
    location_points(rows(field, columns), weighted)
  }
  number <- function(x) format(signif(x, 8L), trim = TRUE, big.mark = ",", scientific = FALSE)
  xy <- function(x) paste0("(", paste(number(x), collapse = ", "), ")")
  winner <- function(items) paste(items, collapse = ", ")
  tables <- plots <- snapshots <- warning <- NULL
  switch(key,
    factor_rating = {
      out <- location_factor_rating(rows("ratings"))
      rank <- out$ranking
      message <- paste("Highest weighted score:", winner(rank$Site[rank$Best]), "at", number(rank$Score[1L]))
      tables <- list("Site ranking" = rank, "Weighted score by factor" = out$details)
      plots <- list("Weighted scores" = function() location_bar_plot(rank$Score, rank$Site,
                       ifelse(rank$Best, "#0a625a", "#8a9797"), "Weighted score"))
    },
    break_even = {
      out <- location_break_even(rows("sites", c("site", "fixed_cost", "variable_cost")), input$volume)
      rank <- out$costs
      message <- sprintf("At annual volume %s, %s have the lowest cost of %s.",
                         number(input$volume), winner(rank$Site[rank$Best_at_selected_volume]), number(rank$Total_cost[1L]))
      tables <- list("Costs at selected volume" = rank, "Lowest-cost volume intervals" = out$intervals,
                     "Tied optima at crossover points" = out$ties, "Pairwise crossovers" = out$pairs)
      plots <- list("Annual cost curves" = function() {
        x <- seq(0, out$max_volume, length.out = 160L)
        cost <- outer(x, rank$Variable_cost) + rep(rank$Fixed_cost, each = length(x))
        palette <- grDevices::hcl.colors(nrow(rank), "Dark 3")
        matplot(x, cost, type = "l", lty = seq_len(nrow(rank)), lwd = 2, col = palette,
                xlab = "Annual volume", ylab = "Annual cost")
        abline(v = input$volume, col = "grey45", lty = 3)
        if (nrow(rank) <= 8L) legend("topleft", rank$Site, col = palette, lty = seq_len(nrow(rank)), bty = "n", cex = .7)
      })
    },
    distance_measures = {
      locations <- data.frame(Site = c("First point","Second point"), X = c(input$from_x, input$to_x), Y = c(input$from_y, input$to_y))
      analysis_require(nrow(locations) == 2L && all(is.finite(as.matrix(locations[-1L]))), "Enter two finite coordinate pairs.")
      dx <- diff(locations$X)
      dy <- diff(locations$Y)
      methods <- c("Euclidean", "Rectilinear", "Chebyshev")
      values <- vapply(methods, function(method) location_distance(dx, dy, method), numeric(1))
      analysis_require(all(is.finite(values)), "The calculated distances exceed the numeric range.")
      message <- paste(paste(methods, number(values)), collapse = " · ")
      tables <- list("Distance comparison" = data.frame(Metric = methods, Delta_x = dx, Delta_y = dy, Distance = unname(values)))
      plots <- list("Paths between points" = function() {
        location_plot_points(locations)
        x <- locations$X
        y <- locations$Y
        lines(c(x[1L], x[2L], x[2L]), c(y[1L], y[1L], y[2L]), col = "#0a625a", lwd = 2, lty = 2)
        lines(x, y, col = "#215880", lwd = 2)
        axis_travel <- min(abs(dx), abs(dy))
        diagonal <- c(x[1L] + sign(dx) * axis_travel, y[1L] + sign(dy) * axis_travel)
        lines(c(x[1L], diagonal[1L], x[2L]), c(y[1L], diagonal[2L], y[2L]), col = "#9b343c", lwd = 2, lty = 3)
        legend("bottomright", methods, col = c("#215880", "#0a625a", "#9b343c"), lty = 1:3, bty = "n", cex = .75)
      })
    },
    load_distance = {
      locations <- point_input()
      candidates <- point_input("candidates", FALSE)
      out <- location_load_distance(locations, candidates, input$metric)
      rank <- out$ranking
      message <- sprintf("Lowest %s load-distance among entered candidates: %s at %s.",
                         tolower(input$metric), winner(rank$Candidate[rank$Best]), number(rank$Score[1L]))
      tables <- list("Candidate ranking" = rank, "Load × distance calculations" = out$details)
      plots <- list("Candidate scores" = function() location_bar_plot(rank$Score, rank$Candidate,
                        ifelse(rank$Best, "#0a625a", "#8a9797"), "Load × distance"))
    },
    gravity = , squared_gravity = {
      locations <- point_input()
      out <- location_gravity(locations)
      message <- paste("Centre of gravity:", xy(out$center))
      if (key == "squared_gravity") message <- paste(message, "Minimum weighted squared distance:", number(out$totals[4L]))
      tables <- list("Centre and weighted sums" = data.frame(X = out$center[1L], Y = out$center[2L], t(out$totals)),
                     "Point contributions" = out$details)
      plots <- list("Locations and weighted center" = function() location_plot_points(locations, out$center))
    },
    rectilinear = {
      locations <- point_input()
      out <- location_weighted_median(locations)
      message <- sprintf("Minimum weighted distance %s. Optimal X interval [%s] and Y interval [%s].",
                         number(out$cost), paste(number(out$x$range), collapse = ", "), paste(number(out$y$range), collapse = ", "))
      tables <- list("Optimal coordinates and intervals" = data.frame(X = out$point[1L], Y = out$point[2L],
                       X_min = out$x$range[1L], X_max = out$x$range[2L], Y_min = out$y$range[1L], Y_max = out$y$range[2L],
                       Total_weighted_distance = out$cost),
                     "X median calculations" = out$x$steps, "Y median calculations" = out$y$steps, "Weighted distances" = out$costs)
      plots <- list("Points and optimal region" = function() location_plot_points(locations, out$point,
                                           ranges = list(x = out$x$range, y = out$y$range)))
    },
    euclidean = {
      locations <- point_input()
      out <- location_weiszfeld(locations, input$tolerance, input$max_iterations)
      message <- sprintf("Last iterate %s with weighted Euclidean distance %s. %s", xy(out$point), number(out$objective), out$status)
      if (!out$convergence) warning <- "Increase the iteration limit or review the path before adopting this facility coordinate."
      tables <- list("Iteration path and objective" = out$trace)
      snapshots <- out$calculations
      plots <- list("Weiszfeld path" = function() {
        first <- out$trace[1L, c("From_x","From_y")]
        end <- out$trace[c("To_x","To_y")]
        names(first) <- names(end)
        location_plot_points(locations, out$point, path = as.matrix(rbind(first, end)))
      })
    },
    minimax = {
      locations <- point_input(weighted = FALSE)
      out <- location_minimax(locations)
      message <- paste("Minimum worst-case distance", number(out$radius), "with optimal endpoints",
                       xy(out$segment[1L, ]), "and", xy(out$segment[2L, ]))
      tables <- list("Optimal endpoints" = data.frame(Endpoint = 1:2, out$segment, Maximum_distance = out$radius),
                     "Transformed points" = out$transformed, "Bounds c1 to c5" = out$bounds)
      plots <- list("Optimal segment and existing sites" = function() location_plot_points(locations, segment = out$segment))
    },
    contours = {
      locations <- point_input()
      candidates <- if (nzchar(trimws(input$candidates))) point_input("candidates", FALSE) else NULL
      out <- location_contours(locations, candidates, analysis_number_list(input$levels, "cost levels"))
      message <- paste("Minimum weighted rectilinear distance", number(out$median$cost),
                       "· Chosen contours", paste(number(out$levels), collapse = ", "))
      tables <- list("Candidate regions" = out$alternatives,
                     "Contour levels" = data.frame(Cost = out$levels, Above_minimum = out$levels - out$median$cost))
      plots <- list("Iso-cost contours" = function() {
        plot(NA, xlim = range(out$x), ylim = range(out$y), asp = 1, xlab = "X coordinate", ylab = "Y coordinate")
        grid(col = "grey92")
        levels <- out$levels[out$levels > out$median$cost]
        if (length(levels)) contour(out$x, out$y, out$cost, levels = levels, add = TRUE, col = "#0a625a", lwd = 2)
        if (any(out$levels == out$median$cost)) {
          x <- out$median$x$range
          y <- out$median$y$range
          if (diff(x) == 0 && diff(y) == 0) points(x[1L], y[1L], pch = 18, col = "#0a625a") else
            rect(x[1L], y[1L], x[2L], y[2L], border = "#0a625a", lwd = 2)
        }
        points(locations$X, locations$Y, pch = 19, col = "grey25")
        if (!is.null(candidates)) {
          points(candidates$X, candidates$Y, pch = 4, col = "#215880")
          text(candidates$X, candidates$Y, labels = candidates$Site, pos = 3, cex = .75)
        }
      })
    },
    allocation = {
      facilities <- rows("facilities", c("facility", "capacity", "fixed_cost"))
      customers <- rows("customers", c("customer", "demand", if (input$demand_rule == "Partial sales") "unit_price"))
      costs <- rows("costs", c("facility", "customer", "unit_cost"))
      out <- location_allocate(facilities, customers, costs, input$count, input$opening_rule, input$demand_rule)
      if (!out$feasible) stop_data(out$message)
      opened <- if (length(out$opened)) winner(out$opened) else "None"
      message <- sprintf("Optimal facilities: %s. %s %s. Unfilled demand %s.",
        opened, if (input$demand_rule == "Partial sales") "Profit" else "Total cost",
        number(out$objective), number(sum(out$customers$Unfilled_demand)))
      tables <- list("Open facilities and capacity" = out$sites, "Shipments by facility and customer" = analysis_matrix_rows(out$shipments, "Facility"),
                     "Customer fulfillment" = out$customers, "Route costs and quantities" = out$routes,
                     "Opening cost, transport cost and profit" = data.frame(Item = names(out$total), Value = unname(out$total)),
                     "Independent constraint checks" = out$checks)
    }
  )
  list(message = message, tables = tables, plots = plots, snapshots = snapshots, warning = warning)
}
