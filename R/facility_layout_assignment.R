layout_zero_matching <- function(zero) {
  n <- nrow(zero)
  owner <- integer(n)
  seen <- logical(n)
  augment <- function(row) {
    for (col in which(zero[row, ] & !seen)) {
      if (seen[col]) next
      seen[col] <<- TRUE
      if (!owner[col] || augment(owner[col])) {
        owner[col] <<- row
        return(TRUE)
      }
    }
    FALSE
  }
  for (row in seq_len(n)) {
    seen[] <- FALSE
    augment(row)
  }
  owner
}

layout_hungarian <- function(cost) {
  n <- ncol(cost)
  machines <- rownames(cost)
  analysis_require(nrow(cost) <= n, "Each machine needs its own location. Add locations before solving.")
  if (nrow(cost) < n) {
    labels <- make.unique(c(machines, paste("Dummy", seq_len(n - nrow(cost)))))
    cost <- rbind(cost, matrix(0, n - nrow(cost), n))
    rownames(cost) <- labels
  }
  history <- list("Original costs" = cost)
  moves <- list()
  trace <- function(stage, rows = character(), cols = character(), adjustment = NA_real_, owners = NULL) {
    matched <- which(owners > 0L)
    moves[[length(moves) + 1L]] <<- data.frame(
      Stage = stage, Covered_rows = paste(rows, collapse = ", "), Covered_columns = paste(cols, collapse = ", "),
      Uncovered_minimum = adjustment, Independent_zeros = if (is.null(owners)) NA_integer_ else length(matched),
      Independent_zero_pairs = paste(paste(rownames(cost)[owners[matched]], colnames(cost)[matched], sep = " → "), collapse = ", "))
  }
  finish <- function(assignments = NULL, status = "No feasible complete assignment uses the allowed pairs.") {
    list(total = if (is.null(assignments)) NA_real_ else sum(assignments$Cost), assignment = assignments,
         message = status, trace = do.call(rbind, moves), snapshots = history)
  }
  if (any(!is.finite(apply(cost, 1L, min))) || any(!is.finite(apply(cost, 2L, min)))) {
    trace("A row or column has no allowed assignment")
    return(finish())
  }
  reduced <- sweep(cost, 1L, apply(cost, 1L, min), "-")
  history[["Row reduction"]] <- reduced
  trace("Subtract each row minimum")
  reduced <- sweep(reduced, 2L, apply(reduced, 2L, min), "-")
  history[["Column reduction"]] <- reduced
  trace("Subtract each column minimum")
  iteration <- 0L
  repeat {
    zero <- reduced == 0
    owner <- layout_zero_matching(zero)
    matched <- sum(owner > 0L)
    if (matched == n) break
    marked_rows <- !seq_len(n) %in% owner
    marked_cols <- rep(FALSE, n)
    repeat {
      next_cols <- marked_cols | colSums(zero[marked_rows, , drop = FALSE]) > 0L
      next_rows <- marked_rows | seq_len(n) %in% owner[next_cols]
      if (identical(next_rows, marked_rows) && identical(next_cols, marked_cols)) break
      marked_cols <- next_cols
      marked_rows <- next_rows
    }
    adjust <- min(reduced[marked_rows, !marked_cols, drop = FALSE])
    trace(paste("Zero cover", iteration + 1L), rownames(cost)[!marked_rows],
          colnames(cost)[marked_cols], if (is.finite(adjust)) adjust else NA_real_, owner)
    if (!is.finite(adjust)) return(finish())
    analysis_require(adjust > 0, "The zero-cover adjustment could not be calculated.")
    reduced[marked_rows, !marked_cols] <- reduced[marked_rows, !marked_cols] - adjust
    reduced[!marked_rows, marked_cols] <- reduced[!marked_rows, marked_cols] + adjust
    iteration <- iteration + 1L
    history[[paste("Adjustment", iteration)]] <- reduced
  }
  trace("Complete set of independent zeros", owners = owner)
  location <- match(seq_len(n), owner)
  selected <- cost[cbind(seq_len(n), location)]
  analysis_require(is.finite(sum(selected)), "The original assignment cost exceeds the numeric range.")
  finish(data.frame(Machine = rownames(cost), Location = colnames(cost)[location],
                    Cost = selected, Dummy = !rownames(cost) %in% machines),
         "Exact optimum from the Hungarian algorithm.")
}

layout_centroids <- function(rows) {
  department <- analysis_labels(rows$department, "department")
  x <- analysis_numbers(rows$x, "X coordinates", minimum = -.Machine$double.xmax)
  y <- analysis_numbers(rows$y, "Y coordinates", minimum = -.Machine$double.xmax)
  analysis_require(length(department) >= 2L && length(department) <= 40L, "Enter 2 to 40 departments.")
  matrix(c(x, y), ncol = 2L, dimnames = list(department, c("X", "Y")))
}

layout_centroid_distances <- function(positions) {
  as.matrix(stats::dist(positions, method = "manhattan"))
}

layout_swap <- function(order, pair) {
  order[pair] <- order[rev(pair)]
  order
}

layout_swap_scores <- function(flow, distance, ordering, pairs, unit_cost = 1) {
  distance <- unname(distance)
  objective <- function(index) sum(flow * distance[index, index] * unit_cost)
  before <- objective(ordering)
  costs <- vapply(seq_len(nrow(pairs)), function(i) objective(layout_swap(ordering, pairs[i, ])), numeric(1))
  analysis_require(all(is.finite(c(before, costs))), "The calculated exchange costs exceed the numeric range.")
  list(cost = before, alternatives = costs)
}

layout_best_swaps <- function(flow, distance, distance_names = rownames(distance)) {
  names <- rownames(flow)
  pairs <- t(utils::combn(nrow(flow), 2L))
  ordering <- seq_len(nrow(flow))
  initial <- sum(flow * unname(distance))
  trace <- list()
  repeat {
    scores <- layout_swap_scores(flow, distance, ordering, pairs)
    best <- which.min(scores$alternatives)
    accepted <- scores$cost - scores$alternatives[best] >
      1e-10 * max(abs(scores$cost), abs(scores$alternatives[best]), .Machine$double.xmin)
    trace[[length(trace) + 1L]] <- data.frame(
      Iteration = length(trace) + 1L, First = names[pairs[, 1L]], Second = names[pairs[, 2L]],
      Before = scores$cost, After = scores$alternatives, Saving = scores$cost - scores$alternatives,
      Selected = accepted & seq_len(nrow(pairs)) == best
    )
    if (!accepted) break
    ordering <- layout_swap(ordering, pairs[best, ])
  }
  list(order = ordering, initial = initial, cost = scores$cost, location = distance_names[ordering],
       trace = do.call(rbind, trace))
}

layout_pairwise <- function(flow, positions) {
  flow <- layout_square(flow, rownames(positions))
  result <- layout_best_swaps(flow, layout_centroid_distances(positions))
  result$before <- positions
  result$after <- positions[result$order, , drop = FALSE]
  rownames(result$after) <- rownames(positions)
  result
}

layout_qap <- function(flow, distance) {
  flow <- layout_square(flow)
  distance <- layout_square(distance)
  n <- nrow(flow)
  analysis_require(n == nrow(distance) && n >= 2L, "Enter the same number of departments and locations (at least two).")
  if (n > 8L) {
    result <- layout_best_swaps(flow, distance)
    return(c(result, list(method = "Pairwise exchange heuristic. The result is a local solution.")))
  }
  distance <- as.matrix(distance)
  analysis_require(is.finite(sum(flow) * max(distance)), "The calculated assignment costs exceed the numeric range.")
  best <- Inf
  selected <- integer()
  search <- function(position, available) {
    if (!length(available)) {
      cost <- sum(flow * unname(distance[position, position]))
      if (cost < best) {
        best <<- cost
        selected <<- position
      }
      return(invisible(NULL))
    }
    for (index in available) search(c(position, index), available[available != index])
  }
  search(integer(), seq_len(n))
  list(order = selected, location = rownames(distance)[selected], cost = best,
       initial = sum(flow * unname(distance)), evaluated = factorial(n),
       method = "Exact optimum after checking all one-to-one assignments.")
}

layout_fms <- function(rows) {
  label <- analysis_labels(rows$machine, "machine")
  rate <- analysis_numbers(rows$processing_rate, "Processing rate", minimum = .Machine$double.eps)
  visits <- analysis_numbers(rows$visits, "Expected visits per job")
  used <- visits > 0
  analysis_require(any(used), "At least one machine must have a positive expected visit count.")
  limit <- rep(NA_real_, length(rate))
  limit[used] <- rate[used] / visits[used]
  analysis_require(all(is.finite(limit[used])), "The calculated processing limit exceeds the numeric range.")
  system <- min(limit[used])
  list(limit = system, table = data.frame(Machine = label, Processing_rate = rate, Expected_visits = visits,
                                          Jobs_per_time_unit = limit, Bottleneck = used & limit == system))
}
