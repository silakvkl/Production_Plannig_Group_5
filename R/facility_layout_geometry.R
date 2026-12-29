layout_rectangles <- function(rows, departments, width, height) {
  analysis_integer(nrow(rows), 1, 250, "Number of rectangles")
  analysis_require(length(width) == 1L && length(height) == 1L && all(is.finite(c(width, height))) &&
                     width > 0 && height > 0, "Use positive, finite facility dimensions.")
  label <- trimws(rows$department)
  analysis_require(!anyNA(label) && setequal(label, departments), "Provide at least one rectangle for every named department.")
  x <- analysis_numbers(rows$x, "Rectangle left coordinates")
  y <- analysis_numbers(rows$y, "Rectangle bottom coordinates")
  w <- analysis_numbers(rows$width, "Rectangle widths", minimum = .Machine$double.eps)
  h <- analysis_numbers(rows$height, "Rectangle heights", minimum = .Machine$double.eps)
  shape <- data.frame(Department = label, x = x, y = y, right = x + w, top = y + h,
                      width = w, height = h, area = w * h)
  tolerance <- 1e-9 * max(width, height)
  analysis_require(all(shape$right <= width + tolerance & shape$top <= height + tolerance),
                   "One or more department rectangles extend beyond the facility.")
  span_x <- outer(shape$right, shape$right, pmin) - outer(x, x, pmax)
  span_y <- outer(shape$top, shape$top, pmin) - outer(y, y, pmax)
  analysis_require(!any((span_x > tolerance & span_y > tolerance) & upper.tri(span_x)),
                   "Department rectangles overlap. Use separate rectangles that may touch along an edge.")
  touching <- (abs(span_x) <= tolerance & span_y > tolerance) | (span_x > tolerance & abs(span_y) <= tolerance)
  areas <- vapply(departments, function(name) sum(shape$area[label == name]), numeric(1))
  analysis_require(all(is.finite(areas) & areas > 0), "Department areas must be finite and positive.")
  centers <- t(vapply(departments, function(name) {
    indices <- which(label == name)
    reached <- indices[1L]
    repeat {
      connected <- indices[colSums(touching[reached, indices, drop = FALSE]) > 0]
      if (all(connected %in% reached)) break
      reached <- union(reached, connected)
    }
    analysis_require(length(reached) == length(indices), paste("The rectangles for", name, "must share a connected footprint."))
    proportions <- shape$area[indices] / areas[[name]]
    c(X = sum((x[indices] + w[indices] / 2) * proportions), Y = sum((y[indices] + h[indices] / 2) * proportions))
  }, numeric(2)))
  adjacency <- matrix(FALSE, length(departments), length(departments), dimnames = list(departments, departments))
  for (i in seq_along(departments)) {
    adjacency[i, ] <- departments %in% label[colSums(touching[label == departments[i], , drop = FALSE]) > 0]
  }
  diag(adjacency) <- FALSE
  list(shape = shape, areas = areas, centers = centers, adjacency = adjacency, width = width, height = height)
}

layout_check_redraw <- function(before, after, pair) {
  analysis_require(all(abs(before$areas - after$areas) <= 1e-7 * before$areas),
                   "A redraw must preserve each department's area.")
  left <- before$shape
  right <- after$shape
  width <- outer(left$right, right$right, pmin) - outer(left$x, right$x, pmax)
  height <- outer(left$top, right$top, pmin) - outer(left$y, right$y, pmax)
  intersection <- pmax(width, 0) * pmax(height, 0)
  unchanged <- outer(left$Department, right$Department, "==") | outer(left$Department %in% pair, right$Department %in% pair, "&")
  original_area <- rowSums(intersection * unchanged)
  analysis_require(all(abs(original_area - left$area) <= 1e-7 * left$area),
                   "A redraw may only redivide the combined footprint of the selected pair.")
}

layout_geometric_craft <- function(flow, rows, width, height, cost, redraws = NULL) {
  flow <- layout_square(flow)
  labels <- rownames(flow)
  analysis_require(length(labels) >= 2L, "Use at least two departments for CRAFT.")
  current <- layout_rectangles(rows, labels, width, height)
  initial <- current
  pair_index <- t(utils::combn(seq_along(labels), 2L))
  first <- labels[pair_index[, 1L]]
  second <- labels[pair_index[, 2L]]
  rates <- if (is.matrix(cost)) layout_square(cost, labels) else analysis_numbers(cost, "Unit movement cost")
  if (!is.null(redraws)) {
    redraws$iteration <- analysis_numbers(redraws$iteration, "Redraw iteration", minimum = 1, whole = TRUE)
  }
  candidates <- list()
  history <- list(Initial = current)
  states <- list(current$centers)
  actual <- function(layout) sum(layout_cost(flow, layout_centroid_distances(layout$centers), rates))
  summary <- data.frame(Iteration = 0, First = "", Second = "", Predicted_cost = NA_real_, Actual_cost = actual(initial))
  status <- "No eligible centroid exchange predicts a cost reduction."
  repeat {
    iter <- length(candidates) + 1L
    equal <- abs(current$areas[first] - current$areas[second]) <= 1e-7 * pmin(current$areas[first], current$areas[second])
    adjacent <- current$adjacency[pair_index]
    allowed <- adjacent | equal
    scores <- layout_swap_scores(flow, layout_centroid_distances(current$centers), seq_along(labels), pair_index, rates)
    improving <- allowed & scores$cost - scores$alternatives > 1e-9 * max(abs(scores$cost), .Machine$double.xmin)
    predicted <- ifelse(allowed, scores$alternatives, NA_real_)
    selected <- rep(FALSE, length(allowed))
    if (any(improving)) {
      index <- which.min(ifelse(improving, predicted, Inf))
      selected[index] <- TRUE
    }
    candidates[[iter]] <- data.frame(Iteration = iter, First = first, Second = second, Adjacent = adjacent,
      Equal_area = unname(equal), Eligible = allowed, Current_cost = scores$cost,
      Predicted_cost = predicted, Predicted_saving = scores$cost - predicted, Selected = selected)
    if (!any(selected)) break
    pair <- c(first[index], second[index])
    specified <- if (!is.null(redraws)) redraws[redraws$iteration == iter, , drop = FALSE] else NULL
    if (!is.null(specified) && nrow(specified) > 0L) {
      next_layout <- layout_rectangles(specified, labels, width, height)
      layout_check_redraw(current, next_layout, pair)
    } else if (equal[index]) {
      shape <- current$shape[c("Department", "x", "y", "width", "height")]
      names(shape)[1L] <- "department"
      shape$department <- ifelse(shape$department == pair[1L], pair[2L],
                                 ifelse(shape$department == pair[2L], pair[1L], shape$department))
      next_layout <- layout_rectangles(shape, labels, width, height)
    } else {
      status <- sprintf("Iteration %d needs a redraw for %s and %s. Enter the full layout after their exchange to continue.",
                        iter, pair[1L], pair[2L])
      break
    }
    if (any(vapply(states, identical, logical(1), next_layout$centers))) {
      status <- "An earlier set of centroids recurred. Iteration stopped at the last verified layout."
      break
    }
    current <- next_layout
    states[[length(states) + 1L]] <- current$centers
    history[[paste("Iteration", iter)]] <- current
    summary <- rbind(summary, data.frame(Iteration = iter, First = pair[1L], Second = pair[2L],
                                         Predicted_cost = predicted[index], Actual_cost = actual(current)))
  }
  list(initial = initial, final = current, history = history, scores = do.call(rbind, candidates),
       summary = summary, status = status)
}

layout_adjacent_scores <- function(adjacency, relationship) {
  relation <- relationship$matrix[rownames(adjacency), colnames(adjacency)]
  indices <- which(adjacency & upper.tri(adjacency), arr.ind = TRUE)
  values <- c(A = 64, E = 16, I = 4, O = 1, U = 0, X = -1024)
  rows <- data.frame(First = rownames(adjacency)[indices[, 1L]], Second = colnames(adjacency)[indices[, 2L]],
                     Rating = relation[indices], Points = unname(values[relation[indices]]))
  list(score = sum(rows$Points), table = rows)
}

layout_sweep_grid <- function(placement, area, columns, rows, sweep) {
  facility <- matrix(".", rows, columns)
  strips <- split(seq_len(columns), ceiling(seq_len(columns) / sweep))
  positions <- lapply(seq_along(strips), function(i) {
    y <- if (i %% 2L) seq_len(rows) else rev(seq_len(rows))
    cbind(rep(y, each = length(strips[[i]])), rep(strips[[i]], times = rows))
  })
  positions <- do.call(rbind, positions)
  allocation <- rep(placement, area[placement])
  facility[positions[seq_along(allocation), , drop = FALSE]] <- allocation
  facility
}

layout_grid_adjacency <- function(grid, labels) {
  result <- matrix(FALSE, length(labels), length(labels), dimnames = list(labels, labels))
  edges <- rbind(cbind(as.vector(grid[-1L, , drop = FALSE]), as.vector(grid[-nrow(grid), , drop = FALSE])),
                 cbind(as.vector(grid[, -1L, drop = FALSE]), as.vector(grid[, -ncol(grid), drop = FALSE])))
  edges <- edges[edges[, 1L] %in% labels & edges[, 2L] %in% labels & edges[, 1L] != edges[, 2L], , drop = FALSE]
  if (nrow(edges)) {
    result[cbind(match(edges[, 1L], labels), match(edges[, 2L], labels))] <- TRUE
  }
  result | t(result)
}

layout_area_vector <- function(rows, labels, whole = FALSE) {
  names <- analysis_labels(rows$department, "department")
  analysis_require(setequal(names, labels), "The area table and relationship chart must use the same departments.")
  values <- analysis_numbers(rows$area, "Department area", minimum = if (whole) 1 else .Machine$double.eps, whole = whole)
  setNames(values, names)[labels]
}

layout_aldep <- function(relationship, area_rows, columns, rows, sweep, seed = NULL,
                         trials = 1L, specified_order = character(), fallback = character()) {
  labels <- rownames(relationship$matrix)
  analysis_require(!"." %in% labels, "Use a department label other than the empty grid marker (.).")
  columns <- analysis_integer(columns, 1, 80, "Facility columns")
  rows <- analysis_integer(rows, 1, 80, "Facility rows")
  sweep <- analysis_integer(sweep, 1, columns, "Sweep width")
  trials <- analysis_integer(trials, 1, 200, "Number of layouts to try")
  area <- layout_area_vector(area_rows, labels, whole = TRUE)
  analysis_require(sum(area) <= columns * rows, "The total department area exceeds the facility grid.")
  if (length(specified_order)) {
    analysis_require(setequal(specified_order, labels) && !anyDuplicated(specified_order),
                     "Enter every department exactly once in the specified sweep order.")
    orders <- list(specified_order)
  } else {
    analysis_require(!length(fallback) || (all(fallback %in% labels) && !anyDuplicated(fallback)),
                     "Fallback order must contain unique department labels from the relationship chart.")
    if (!is.null(seed)) {
      seed <- analysis_integer(seed, 0, .Machine$integer.max, "Random seed")
      had_seed <- exists(".Random.seed", envir = .GlobalEnv, inherits = FALSE)
      if (had_seed) previous_seed <- get(".Random.seed", envir = .GlobalEnv)
      on.exit(if (had_seed) assign(".Random.seed", previous_seed, envir = .GlobalEnv) else
        rm(".Random.seed", envir = .GlobalEnv), add = TRUE)
      set.seed(seed)
    }
    orders <- lapply(seq_len(trials), function(i) {
      preference <- if (is.null(seed)) labels else sample(labels)
      path <- preference[if (is.null(seed)) (i - 1L) %% length(labels) + 1L else 1L]
      while (length(path) < length(labels)) {
        unused <- setdiff(preference, path)
        rating <- relationship$matrix[tail(path, 1L), unused]
        high <- unused[rating == "A"]
        if (!length(high)) high <- unused[rating == "E"]
        if (!length(high)) high <- intersect(fallback, unused)
        if (!length(high)) return(NULL)
        path <- c(path, high[1L])
      }
      path
    })
  }
  complete <- which(!vapply(orders, is.null, logical(1)))
  analysis_require(length(complete) > 0L, "No trial reached all departments through A or E links. Supply a fallback order or a complete sweep order.")
  layouts <- lapply(orders[complete], layout_sweep_grid, area = area, columns = columns, rows = rows, sweep = sweep)
  evaluated <- lapply(layouts, function(grid) layout_adjacent_scores(layout_grid_adjacency(grid, labels), relationship))
  score <- vapply(evaluated, function(result) result$score, numeric(1))
  winner <- which.max(score)
  list(grid = layouts[[winner]], layouts = setNames(layouts, paste("Trial", complete)),
       table = data.frame(Trial = complete, Order = vapply(orders[complete], paste, character(1), collapse = " > "),
                          Score = score, Selected = seq_along(score) == winner),
       area = data.frame(Department = labels, Required = unname(area),
                         Assigned = as.integer(table(factor(layouts[[winner]], levels = labels)))),
       edges = evaluated[[winner]]$table, score = score[winner], completed = length(complete), attempted = length(orders))
}

layout_corelap <- function(relationship, area_rows, position_scores = NULL, tie_order = character()) {
  labels <- rownames(relationship$matrix)
  area <- layout_area_vector(area_rows, labels)
  values <- c(A = 6, E = 5, I = 4, O = 3, U = 2, X = 1)
  strength <- matrix(unname(values[relationship$matrix]), length(labels), dimnames = list(labels, labels))
  diag(strength) <- 0
  tcr <- rowSums(strength)
  analysis_require(!length(tie_order) || (all(tie_order %in% labels) && !anyDuplicated(tie_order)),
                   "Use unique department labels from the chart for priority when ratings tie.")
  if (!is.null(position_scores)) {
    position_scores$step <- analysis_numbers(position_scores$step, "Position step", minimum = 2, whole = TRUE)
    position_scores$score <- analysis_numbers(position_scores$score, "Placing rating", minimum = -.Machine$double.xmax)
    position_scores$department <- trimws(position_scores$department)
    analysis_require(all(position_scores$department %in% labels) &&
                       all(!is.na(position_scores$position) & nzchar(trimws(position_scores$position))) &&
                       !anyDuplicated(position_scores[c("step", "department", "position")]),
                     "Use named, unique candidate positions for a valid step and department.")
  }
  order <- character()
  trace <- list()
  for (step in seq_along(labels)) {
    remaining <- setdiff(labels, order)
    if (step == 1L) {
      top <- remaining[tcr[remaining] == max(tcr)]
      candidates <- top[area[top] == max(area[top])]
      heading <- "Highest TCR and largest area"
      points <- tcr[remaining]
    } else {
      points <- apply(strength[remaining, order, drop = FALSE], 1L, max)
      candidates <- remaining[points == max(points)]
      heading <- "Strongest relationship to a placed department"
    }
    preferred <- intersect(tie_order, candidates)
    chosen <- if (length(candidates) == 1L) candidates else head(preferred, 1L)
    trace[[step]] <- data.frame(Step = step, Department = remaining, Rating = unname(points),
                                Rule = heading, Best = remaining %in% candidates, Selected = remaining %in% chosen)
    if (!length(chosen)) break
    order <- c(order, chosen)
  }
  positions <- data.frame(Step = 1L, Department = order[1L], Position = "Facility center", Score = NA_real_, Best = TRUE)
  if (!length(order)) positions <- positions[0L, ]
  if (!is.null(position_scores)) {
    for (step in seq_along(order)[-1L]) {
      matching <- position_scores$step == step & position_scores$department == order[step]
      options <- position_scores[matching, , drop = FALSE]
      if (nrow(options)) {
        positions <- rbind(positions, data.frame(Step = step, Department = order[step], Position = options$position,
                                                 Score = options$score, Best = options$score == max(options$score)))
      }
    }
  }
  list(tcr = data.frame(Department = labels, Area = unname(area), Total_closeness_rating = unname(tcr)),
       order = order, trace = do.call(rbind, trace), positions = positions)
}

layout_relationship_order <- function(relationship, tie_order = character()) {
  labels <- rownames(relationship$matrix)
  analysis_require(!length(tie_order) || (all(tie_order %in% labels) && !anyDuplicated(tie_order)),
                   "Use unique department labels from the chart for priority when ratings tie.")
  grades <- c("A", "E", "I", "O", "U", "X")
  placed <- character()
  trace <- list()
  for (i in seq_along(labels)) {
    remaining <- setdiff(labels, placed)
    basis <- if (i == 1L) labels else placed
    scores <- t(vapply(remaining, function(dept) {
      codes <- relationship$matrix[dept, basis]
      tabulate(match(codes, grades), nbins = length(grades))
    }, integer(length(grades))))
    # Initial selection uses only A and E counts. Subsequent combinations prefer A, E and I.
    priority <- if (i == 1L) scores[, 1:2, drop = FALSE] else
      cbind(scores[, 1:3, drop = FALSE], -scores[, 6L])
    ranking <- do.call(order, lapply(as.data.frame(priority), function(value) -value))
    best <- priority[ranking[1L], ]
    candidates <- remaining[rowSums(sweep(priority, 2L, best, "==")) == ncol(priority)]
    specified <- intersect(tie_order, candidates)
    chosen <- if (length(candidates) == 1L) candidates else head(specified, 1L)
    trace[[i]] <- data.frame(Step = i, Department = remaining, setNames(as.data.frame(scores), grades),
                              Best = remaining %in% candidates, Selected = remaining %in% chosen)
    if (!length(chosen)) break
    placed <- c(placed, chosen)
  }
  list(order = placed, positions = do.call(rbind, trace))
}
