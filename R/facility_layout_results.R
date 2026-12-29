layout_method_result <- function(key, input) {
  matrix <- function(field, forbidden = FALSE, binary = FALSE) {
    layout_matrix(analysis_read_csv_text(input[[field]]), layout_method_fields(key)[[field]]$label,
                  forbidden, binary)
  }
  rows <- function(field, columns = NULL) analysis_read_csv_text(input[[field]], columns)
  labels <- function(field) {
    value <- input[[field]]
    if (nzchar(trimws(value))) trimws(strsplit(value, ",", fixed = TRUE)[[1L]]) else character()
  }
  optional <- function(field, columns) if (nzchar(trimws(input[[field]]))) rows(field, columns)
  relation <- function() {
    entries <- rows("pairs")
    analysis_require(all(c("from", "to", "rating") %in% names(entries)), "Use the from, to and rating headers. Reason is optional.")
    layout_relationship(entries)
  }
  rectangles <- c("department", "x", "y", "width", "height")
  matrix_rows <- analysis_matrix_rows
  number <- function(x) format(signif(x, 8L), trim = TRUE, big.mark = ",", scientific = FALSE)
  plots <- NULL
  snapshots <- NULL
  warning <- NULL
  switch(key,
    from_to = {
      flow <- matrix("flow")
      distance <- matrix("distance")
      ans <- layout_from_to(flow, distance, input$rate)
      message <- paste("Total handling cost:", number(ans$total))
      if (nrow(ans$ranking)) {
        message <- paste0(message, ". The matrix highlights the highest movement cost (", number(ans$ranking$Cost[1L]), ").")
      }
      tables <- list("Cell costs and totals" = matrix_rows(ans$table, "From / To"),
                     "Highest cell costs" = ans$ranking, Trips = matrix_rows(flow),
                     Distances = matrix_rows(distance))
    },
    rel = {
      ans <- relation()
      message <- sprintf("%d department pairs. %d undesirable relationships (X).",
                         nrow(ans$pairs), sum(ans$pairs$Rating == "X"))
      tables <- list("REL matrix" = matrix_rows(ans$matrix, "Department"), "Ratings and reasons" = ans$pairs)
    },
    routings = {
      ans <- layout_routings(rows("routes", c("part", "quantity", "factor", "route")), labels("departments"))
      message <- sprintf("%s directed moves. %s equivalent moves involve backtracking.",
                         number(sum(ans$flow)), number(sum(ans$moves$Moves[ans$moves$Backtracking])))
      tables <- list("Directed flow matrix" = matrix_rows(ans$flow, "From / To"),
                     "Consecutive moves and backtracking" = ans$moves)
    },
    roc = {
      ends <- function(field) if (length(labels(field))) analysis_number_list(input[[field]], field) else integer()
      job <- matrix("matrix", binary = TRUE)
      ans <- layout_roc(job, ends("row_ends"), ends("col_ends"))
      message <- sprintf("%d cell blocks shown, with %d exceptional operations under those boundaries.",
                         nrow(ans$cells), nrow(ans$exceptional))
      tables <- list("Final machine–part matrix" = matrix_rows(ans$matrix, "Machine"),
                     "Detected or specified cells" = ans$cells, "Exceptional elements" = ans$exceptional,
                     "Iteration ranks" = ans$trace)
      snapshots <- lapply(ans$snapshots, matrix_rows, label = "Machine")
      plots <- list("Machine–part blocks" = function() layout_plot_roc(ans))
    },
    hungarian = {
      ans <- layout_hungarian(matrix("matrix", forbidden = TRUE))
      message <- if (is.finite(ans$total)) paste(ans$message, "Total cost:", number(ans$total)) else ans$message
      tables <- if (is.finite(ans$total)) list("Selected assignments" = ans$assignment) else list()
      tables[["Hungarian steps"]] <- ans$trace
      snapshots <- lapply(ans$snapshots, matrix_rows, label = "Machine")
      warning <- if (!is.finite(ans$total)) ans$message
    },
    craft = {
      ans <- layout_pairwise(matrix("flow"), layout_centroids(rows("centers", c("department", "x", "y"))))
      message <- sprintf("Local centroid solution. Cost falls from %s to %s.", number(ans$initial), number(ans$cost))
      tables <- list("All candidate exchanges" = ans$trace, "Initial centroids" = matrix_rows(ans$before, "Department"),
                     "Final centroids" = matrix_rows(ans$after, "Department"))
      plots <- list("Initial centroids" = function() layout_plot_points(ans$before, "Initial centroids"),
                    "Final centroids" = function() layout_plot_points(ans$after, "Final centroids"))
    },
    geometric_craft = {
      rates <- if (nzchar(trimws(input$rates))) matrix("rates") else input$rate
      ans <- layout_geometric_craft(matrix("flow"), rows("rectangles", rectangles), input$building_width,
        input$building_height, rates, optional("redraws", c("iteration", rectangles)))
      message <- sprintf("Verified cost changes from %s to %s. %s", number(ans$summary$Actual_cost[1L]),
                         number(tail(ans$summary$Actual_cost, 1L)), ans$status)
      tables <- list("Predicted and actual selected exchanges" = ans$summary, "Eligible exchanges and predictions" = ans$scores,
                     "Verified final department areas" = data.frame(Department = names(ans$final$areas),
                                                                    Area = unname(ans$final$areas)),
                     "Final rectangles" = ans$final$shape)
      snapshots <- lapply(ans$history, function(result) matrix_rows(result$centers, "Department"))
      plots <- lapply(ans$history, function(result) { force(result); function() layout_plot_rectangles(result, "Verified layout") })
    },
    qap = {
      flow <- matrix("flow")
      distance <- matrix("distance")
      ans <- layout_qap(flow, distance)
      message <- paste(ans$method, "Total weighted movement cost:", number(ans$cost))
      if (!is.null(ans$evaluated)) message <- paste(message, number(ans$evaluated), "assignments evaluated.")
      tables <- list(Assignment = data.frame(Department = rownames(flow), Location = ans$location),
                     "Pairwise cost contributions" = matrix_rows(flow * unname(distance[ans$location, ans$location])))
      if (!is.null(ans$trace)) tables[["Exchange history"]] <- ans$trace
    },
    aldep = {
      rel <- relation()
      seed <- if (nzchar(trimws(input$seed))) suppressWarnings(as.numeric(input$seed)) else NULL
      ans <- layout_aldep(rel, rows("area", c("department", "area")), input$columns, input$rows, input$sweep,
                          seed, input$trials, labels("sequence"), labels("fallback"))
      message <- sprintf("Best score among %d complete layouts from %d tries: %s.",
                         ans$completed, ans$attempted, number(ans$score))
      tables <- list("Compared layouts" = ans$table, "Area verification" = ans$area, "Adjacent relationships" = ans$edges)
      plots <- lapply(ans$layouts, function(grid) {
        force(grid)
        function() layout_plot_grid(grid, "ALDEP sweep", rownames(rel$matrix))
      })
    },
    corelap = {
      rel <- relation()
      ans <- layout_corelap(rel, rows("area", c("department", "area")),
                            optional("positions", c("step", "department", "position", "score")), labels("priority"))
      message <- if (length(ans$order)) paste("Placement order:", paste(ans$order, collapse = " → ")) else "The initial ranking is tied."
      if (length(ans$order) < nrow(rel$matrix)) warning <- "Enter priority for departments tied under the slide's ranking rules to continue the order."
      tables <- list("Total closeness ratings" = ans$tcr, "Order criteria" = ans$trace, "Candidate position scores" = ans$positions)
    },
    block = {
      rel <- relation()
      ans <- layout_relationship_order(rel, labels("priority"))
      message <- if (length(ans$order)) paste("Relationship sequence:", paste(ans$order, collapse = " → ")) else "Initial closeness scores are tied."
      if (length(ans$order) < nrow(rel$matrix)) warning <- "Enter priority for departments still tied to complete the relationship order."
      tables <- list("Placement ranking" = ans$positions, "Relationship matrix" = matrix_rows(rel$matrix))
      plots <- list("Relationship diagram" = function() layout_plot_relationships(rel, ans$order))
      area <- NULL
      for (id in c("first_layout", "second_layout")) {
        block <- optional(id, rectangles)
        if (is.null(block)) next
        building <- layout_rectangles(block, rownames(rel$matrix), input$building_width, input$building_height)
        if (!is.null(area)) analysis_require(all(abs(area - building$areas) <= 1e-7 * area),
                                              "The two layouts must preserve the same department areas.")
        area <- building$areas
        score <- layout_adjacent_scores(building$adjacency, rel)
        name <- if (id == "first_layout") "Layout A" else "Layout B"
        message <- paste0(message, " ", name, " score: ", number(score$score), ".")
        tables[[paste(name, "adjacent pairs")]] <- score$table
        tables[[paste(name, "department areas")]] <- data.frame(Department = names(area), Area = unname(area))
        plots[[name]] <- local({ result <- building; function() layout_plot_rectangles(result, "Block layout") })
      }
    },
    fms = {
      ans <- layout_fms(rows("machines", c("machine", "processing_rate", "visits")))
      message <- sprintf("System throughput is at most %s jobs per time unit. Bottleneck: %s.",
                         number(ans$limit), paste(ans$table$Machine[which(ans$table$Bottleneck)], collapse = ", "))
      tables <- list("Machine capacity limits" = ans$table)
    }
  )
  list(message = message, tables = tables, plots = plots, snapshots = snapshots, warning = warning)
}
