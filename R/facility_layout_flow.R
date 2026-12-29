layout_matrix <- function(rows, label, forbidden = FALSE, binary = FALSE) {
  maximum <- if (binary) 50 else 40
  analysis_require(ncol(rows) >= 2L && nrow(rows) <= maximum && ncol(rows) <= maximum + 1L,
                   sprintf("Use one label column and up to %d rows and value columns in %s.", maximum, label))
  row_labels <- analysis_labels(rows[[1L]], "row")
  col_labels <- analysis_labels(names(rows)[-1L], "column")
  values <- trimws(as.character(as.matrix(rows[-1L])))
  blocked <- if (forbidden) !is.na(values) & toupper(values) == "M" else rep(FALSE, length(values))
  values[blocked] <- "0"
  parsed <- analysis_numbers(values, label, whole = binary)
  analysis_require(!binary || all(parsed %in% c(0, 1)), paste(label, "requires 0 or 1 in every cell."))
  parsed[blocked] <- Inf
  matrix(parsed, nrow(rows), dimnames = list(row_labels, col_labels))
}

layout_square <- function(matrix, labels = rownames(matrix)) {
  analysis_require(setequal(rownames(matrix), labels) && setequal(colnames(matrix), labels),
                   "The square matrix must contain all entity names once as rows and once as columns.")
  matrix[labels, labels, drop = FALSE]
}

layout_cost <- function(flow, distance, cost = 1) {
  distance <- layout_square(distance, rownames(flow))
  cost <- flow * distance * cost
  analysis_require(all(is.finite(cost)) && is.finite(sum(cost)), "The calculated transport cost exceeds the numeric range.")
  cost
}

layout_from_to <- function(flow, distance, rate) {
  flow <- layout_square(flow)
  rate <- analysis_numbers(rate, "Unit movement cost")
  cost <- layout_cost(flow, distance, rate)
  cells <- which(cost > 0, arr.ind = TRUE)
  positive <- data.frame(From = rownames(cost)[cells[, 1L]], To = colnames(cost)[cells[, 2L]],
                         Trips = flow[cells], Distance = distance[rownames(flow), colnames(flow)][cells],
                         Unit_cost = rep(rate, nrow(cells)), Cost = cost[cells])
  positive <- positive[order(-positive$Cost), , drop = FALSE]
  totals <- rbind(cbind(cost, Total_out = rowSums(cost)), Total_in = c(colSums(cost), sum(cost)))
  list(total = sum(cost), table = totals, ranking = positive)
}

layout_routings <- function(rows, departments) {
  departments <- analysis_labels(departments, "department")
  analysis_require(length(departments) >= 2L && length(departments) <= 40L, "Enter 2 to 40 departments in intended flow order.")
  parts <- analysis_labels(rows$part, "part")
  quantity <- analysis_numbers(rows$quantity, "Quantity")
  factor <- analysis_numbers(rows$factor, "Handling factor", minimum = .Machine$double.eps)
  pieces <- strsplit(paste0(rows$route, ">END"), ">", fixed = TRUE)
  moves <- lapply(seq_along(parts), function(i) {
    path <- trimws(head(pieces[[i]], -1L))
    analysis_require(length(path) >= 2L && all(path %in% departments),
                     paste("Enter a valid route with at least two stops for part", parts[i]))
    from <- head(path, -1L)
    to <- tail(path, -1L)
    analysis_require(all(from != to), paste("Consecutive stops must differ for part", parts[i]))
    data.frame(Part = parts[i], From = from, To = to, Quantity = quantity[i], Handling_factor = factor[i],
               Moves = quantity[i] * factor[i], Backtracking = match(from, departments) > match(to, departments))
  })
  moves <- do.call(rbind, moves)
  flow <- matrix(0, length(departments), length(departments), dimnames = list(departments, departments))
  for (i in seq_len(nrow(moves))) {
    flow[moves$From[i], moves$To[i]] <- flow[moves$From[i], moves$To[i]] + moves$Moves[i]
  }
  analysis_require(all(is.finite(flow)), "The calculated equivalent moves exceed the numeric range.")
  list(flow = flow, moves = moves)
}

layout_relationship <- function(rows) {
  left <- trimws(rows$from)
  right <- trimws(rows$to)
  labels <- unique(c(rbind(left, right)))
  analysis_labels(labels, "department")
  rating <- toupper(trimws(rows$rating))
  codes <- c("A", "E", "I", "O", "U", "X")
  analysis_require(length(labels) <= 40L && all(left != right) && all(rating %in% codes),
                   "Use distinct departments and a rating of A, E, I, O, U or X for each pair.")
  matrix <- matrix("", length(labels), length(labels), dimnames = list(labels, labels))
  one_way <- cbind(match(left, labels), match(right, labels))
  two_way <- rbind(one_way, one_way[, 2:1, drop = FALSE])
  analysis_require(!anyDuplicated(as.data.frame(two_way)) && nrow(rows) == choose(length(labels), 2L),
                   "Enter exactly one rating for each unordered department pair.")
  matrix[two_way] <- rep(rating, 2L)
  reasons <- if ("reason" %in% names(rows)) rows$reason else rep("", nrow(rows))
  list(matrix = matrix, pairs = data.frame(From = left, To = right, Rating = rating, Reason = reasons))
}

layout_roc <- function(job, row_ends = integer(), col_ends = integer()) {
  current <- job
  snapshots <- list(Original = job)
  trace <- list()
  repeat {
    iteration <- length(trace) + 1L
    row_value <- drop(current %*% 2^rev(seq_len(ncol(current)) - 1L))
    row_order <- order(-row_value, seq_along(row_value))
    after_rows <- current[row_order, , drop = FALSE]
    col_value <- drop(crossprod(after_rows, 2^rev(seq_len(nrow(current)) - 1L)))
    col_order <- order(-col_value, seq_along(col_value))
    next_matrix <- after_rows[, col_order, drop = FALSE]
    name <- paste("Iteration", iteration)
    trace[[iteration]] <- rbind(
      data.frame(Iteration = iteration, Axis = "Row", Entity = rownames(current), Binary_value = row_value,
                 New_position = order(row_order)),
      data.frame(Iteration = iteration, Axis = "Column", Entity = colnames(current), Binary_value = col_value,
                 New_position = order(col_order))
    )
    snapshots[[paste(name, "row order")]] <- after_rows
    snapshots[[paste(name, "column order")]] <- next_matrix
    if (identical(next_matrix, current)) break
    current <- next_matrix
  }
  ones <- which(current == 1, arr.ind = TRUE)
  if (!length(row_ends) && !length(col_ends)) {
    # Infer only contiguous and isolated blocks. Overlapping layouts need stated cell boundaries.
    ri <- ci <- 0L
    while (ri < nrow(current) && ci < ncol(current)) {
      active <- ones[ones[, 1L] > ri & ones[, 2L] > ci, , drop = FALSE]
      if (!nrow(active)) break
      r <- ri + 1L
      c <- ci + 1L
      repeat {
        extended_r <- max(c(r, active[active[, 2L] <= c, 1L]))
        extended_c <- max(c(c, active[active[, 1L] <= extended_r, 2L]))
        if (extended_r == r && extended_c == c) break
        r <- extended_r
        c <- extended_c
      }
      if (!any(active[, 1L] <= r & active[, 2L] <= c)) break
      row_ends <- c(row_ends, r)
      col_ends <- c(col_ends, c)
      ri <- r
      ci <- c
    }
  } else {
    analysis_require(length(row_ends) == length(col_ends) &&
                       all(diff(c(0, row_ends)) > 0 & row_ends == floor(row_ends) & row_ends <= nrow(job)) &&
                       all(diff(c(0, col_ends)) > 0 & col_ends == floor(col_ends) & col_ends <= ncol(job)),
                     "Enter matching, increasing whole-number cell ends within the final matrix.")
  }
  row_cell <- findInterval(seq_len(nrow(job)) - 1L, row_ends) + 1L
  col_cell <- findInterval(seq_len(ncol(job)) - 1L, col_ends) + 1L
  outside <- ones[row_cell[ones[, 1L]] != col_cell[ones[, 2L]] |
                    row_cell[ones[, 1L]] > length(row_ends), , drop = FALSE]
  cells <- lapply(seq_along(row_ends), function(i) {
    data.frame(Cell = i, Machines = paste(rownames(current)[row_cell == i], collapse = ", "),
               Parts = paste(colnames(current)[col_cell == i], collapse = ", "),
               Operations = sum(current[row_cell == i, col_cell == i, drop = FALSE]))
  })
  cells <- if (length(cells)) do.call(rbind, cells) else
    data.frame(Cell = integer(), Machines = character(), Parts = character(), Operations = integer())
  list(matrix = current, trace = do.call(rbind, trace), snapshots = snapshots, cells = cells,
       row_ends = row_ends, col_ends = col_ends,
       exceptional = data.frame(Machine = rownames(current)[outside[, 1L]], Part = colnames(current)[outside[, 2L]]))
}
