layout_method_fields <- function(key) {
  field <- analysis_field
  flow <- field("Directed trips matrix (CSV)")
  distance <- field("Distance matrix (CSV)")
  pairs <- field("REL pair table (CSV)")
  area <- field("Department areas (CSV)")
  priority <- field("Department priority for unresolved ties (comma separated, optional)", "text")
  width <- field("Facility width", "number", 100, 0)
  height <- field("Facility height", "number", 50, 0)
  rate <- field("Unit cost per trip per distance unit", "number", 1, 0)
  switch(key,
    from_to = list(flow = flow, distance = distance, rate = rate),
    rel = list(pairs = pairs),
    routings = list(departments = field("Departments in expected flow order (comma separated)", "text"),
                    routes = field("Part quantities, handling factors and routes (CSV)")),
    roc = list(matrix = field("Machine–part matrix with 0 and 1 values (CSV)"),
               row_ends = field("Machine cell end rows (comma separated, optional)", "text"),
               col_ends = field("Part cell end columns (comma separated, optional)", "text")),
    hungarian = list(matrix = field("Machine–location costs (CSV, M marks a forbidden pair)")),
    craft = list(flow = flow, centers = field("Department centroid coordinates (CSV)")),
    geometric_craft = list(flow = flow, rectangles = field("Initial rectangles (CSV)"),
      building_width = width, building_height = height, rate = rate,
      rates = field("Pair-specific unit costs matrix (CSV, optional)"),
      redraws = field("Complete redrawn layouts for selected iterations (CSV, optional)")),
    qap = list(flow = flow, distance = field("Location-to-location distance or movement cost matrix (CSV)")),
    aldep = list(pairs = pairs, area = area, columns = field("Facility columns", "number", 6, 1),
      rows = field("Facility rows", "number", 6, 1), sweep = field("Sweep width in cells", "number", 2, 1),
      trials = field("Candidate starts to try when generating a sequence", "number", 1, 1),
      seed = field("Random seed for reproducible starting and tied choices (optional)", "text"),
      sequence = field("Complete department sequence (comma separated, optional)", "text"),
      fallback = field("Fallback priority when no A or E link remains (comma separated, optional)", "text")),
    corelap = list(pairs = pairs, area = area, priority = priority,
                   positions = field("Candidate positions and placing ratings (CSV, optional)")),
    block = list(pairs = pairs, priority = priority, building_width = width, building_height = height,
                 first_layout = field("Layout A rectangles (CSV, optional)"),
                 second_layout = field("Layout B rectangles (CSV, optional)")),
    fms = list(machines = field("Machine processing rates and expected visits (CSV)"))
  )
}

layout_method_help <- function(key) {
  switch(key,
    from_to = "The first matrix column names the origin. Subsequent headers name destinations. Cell cost = trips × distance × unit movement cost. Enter zero for cells with no movement.",
    rel = "Enter from, to, rating, reason. Include one row per unordered department pair. A, E, I, O, U and X indicate proximity preferences. X highlights an undesirable adjacency.",
    routings = "Use part, quantity, factor, route as headers. Separate consecutive departments in a route with >. Positions in the department list define forward flow.",
    roc = "Put machine names in the first column and part names in the other headers. Import CSV or XLSX, or paste/edit CSV. Supply cell boundaries in final ROC order when you want to assess exceptional operations across chosen cells.",
    hungarian = "Put machine names in the first column and location names in the other headers. The algorithm adds zero-cost dummy machines for excess locations and reads the final costs from the original input.",
    craft = "Enter directed trips and department,x,y. Each trial swaps two centroids and recalculates weighted rectilinear distance. The method returns a local solution for the starting centroids.",
    geometric_craft = "Use department,x,y,width,height for rectangles. Coordinates give the bottom-left corner. Add iteration as the first column for each complete redraw. Same-area exchanges can swap footprints directly. For an unequal-area exchange, provide the redrawn footprints so their real centroids can be checked.",
    qap = "Use one square matrix for directed flows and one for distances or movement cost between sites. Up to eight entities, every assignment is checked. Larger cases use best-improvement exchanges.",
    aldep = "Use department,area to enter each required number of grid cells. Enter a complete sequence or try starts that prioritize A and then E. Use a fallback priority when neither relationship is available. Shared-edge scores are A=64, E=16, I=4, O=1, U=0 and X=−1024.",
    corelap = "Use department,area to enter department areas. Total closeness rating sums A=6, E=5, I=4, O=3, U=2 and X=1. The first department goes in the facility center. To rank later positions, supply step,department,position,score using the placing ratings for your alternatives.",
    block = "Enter the REL pairs as from,to,rating,reason. Optionally compare rectangle layouts with department,x,y,width,height. Multiple rectangles can describe a connected department. A shared edge counts once per department pair.",
    fms = "Use machine,processing_rate,visits. The rates must use the same time unit. Each used machine limits throughput to its processing rate divided by the expected visits per job."
  )
}

layout_plot_points <- function(points, title) {
  plot(points, type = "n", asp = 1, xlab = "X", ylab = "Y", main = title)
  grid(col = "grey89")
  points(points, pch = 19, col = "#0a625a")
  text(points, labels = rownames(points), pos = 3, cex = .8)
}

layout_plot_rectangles <- function(result, title) {
  shape <- result$shape
  centers <- result$centers
  colors <- grDevices::hcl.colors(length(result$areas), "Pastel 1")
  plot(NA, xlim = c(0, result$width), ylim = c(0, result$height),
       asp = 1, xlab = "X", ylab = "Y", main = title, axes = FALSE)
  xticks <- pretty(c(0, result$width))
  yticks <- pretty(c(0, result$height))
  axis(1, at = xticks[xticks >= 0 & xticks <= result$width])
  axis(2, at = yticks[yticks >= 0 & yticks <= result$height], las = 1)
  rect(0, 0, result$width, result$height, border = "grey55")
  rect(shape$x, shape$y, shape$right, shape$top,
       col = colors[match(shape$Department, names(result$areas))], border = "grey45")
  # Repaint shared interior edges of each department with the department fill color.
  for (i in seq_len(nrow(shape))) {
    same <- which(shape$Department == shape$Department[i] & seq_len(nrow(shape)) > i)
    if (!length(same)) next
    color <- colors[match(shape$Department[i], names(result$areas))]
    for (j in same) {
      a <- shape[i, ]
      b <- shape[j, ]
      if (a$right == b$x || b$right == a$x) {
        low <- max(a$y, b$y)
        high <- min(a$top, b$top)
        x <- max(a$x, b$x)
        if (high > low) segments(x, low, x, high, col = color, lwd = 2)
      }
      if (a$top == b$y || b$top == a$y) {
        low <- max(a$x, b$x)
        high <- min(a$right, b$right)
        y <- max(a$y, b$y)
        if (high > low) segments(low, y, high, y, col = color, lwd = 2)
      }
    }
  }
  points(centers, pch = 19, col = "#0a625a")
  text(centers, labels = rownames(centers), pos = 3, cex = .8)
}

layout_plot_grid <- function(grid, title, labels) {
  n <- ncol(grid)
  m <- nrow(grid)
  colors <- c("#ffffff", grDevices::hcl.colors(length(labels), "Pastel 1"))
  xy <- expand.grid(Row = seq_len(m), Column = seq_len(n))
  x <- xy$Column - 1L
  y <- m - xy$Row
  plot(NA, xlim = c(0, n), ylim = c(0, m), asp = 1, xlab = "Columns", ylab = "Rows", main = title)
  rect(x, y, x + 1L, y + 1L, col = colors[match(as.vector(grid), c(".", labels))], border = "grey75")
  if (max(n, m) <= 20L) text(x + .5, y + .5, labels = ifelse(as.vector(grid) == ".", "", as.vector(grid)), cex = .75)
}

layout_plot_roc <- function(result) {
  values <- result$matrix
  m <- nrow(values)
  n <- ncol(values)
  x <- rep(seq_len(n), each = m)
  y <- rep(rev(seq_len(m)), times = n)
  plot(NA, xlim = c(.5, n + .5), ylim = c(.5, m + .5), xlab = "Parts", ylab = "Machines",
       xaxt = "n", yaxt = "n", asp = 1)
  if (n <= 20L) axis(1, seq_len(n), colnames(values), las = 2, cex.axis = .7)
  if (m <= 20L) axis(2, rev(seq_len(m)), rownames(values), las = 2, cex.axis = .7)
  rect(x - .5, y - .5, x + .5, y + .5, col = ifelse(as.vector(values) == 1, "#0a625a", "white"), border = "grey92")
  for (i in seq_along(result$row_ends)) {
    r0 <- if (i == 1L) 0 else result$row_ends[i - 1L]
    c0 <- if (i == 1L) 0 else result$col_ends[i - 1L]
    rect(c0 + .5, m - result$row_ends[i] + .5, result$col_ends[i] + .5, m - r0 + .5, border = "grey25", lwd = 2)
  }
  if (nrow(result$exceptional)) {
    points(match(result$exceptional$Part, colnames(values)), m + 1L - match(result$exceptional$Machine, rownames(values)),
           pch = 4, col = "#a32d35", lwd = 2)
  }
}

layout_plot_relationships <- function(relationship, order) {
  labels <- union(order, rownames(relationship$matrix))
  angle <- pi / 2 - 2 * pi * seq_along(labels) / length(labels)
  pos <- cbind(cos(angle), sin(angle))
  rownames(pos) <- labels
  plot(pos, type = "n", asp = 1, axes = FALSE, xlim = c(-1.25, 1.25), ylim = c(-1.25, 1.25), xlab = "", ylab = "")
  pairs <- relationship$pairs
  show <- pairs$Rating %in% c("A", "E", "I", "X")
  if (any(show)) {
    first <- pos[pairs$From[show], , drop = FALSE]
    second <- pos[pairs$To[show], , drop = FALSE]
    code <- pairs$Rating[show]
    palette <- c(A = "#0a625a", E = "#215880", I = "grey55", X = "#9b343c")
    segments(first[, 1L], first[, 2L], second[, 1L], second[, 2L], col = palette[code],
             lwd = c(A = 3, E = 2, I = 1, X = 2)[code], lty = ifelse(code == "X", 2, 1))
  }
  points(pos, pch = 21, bg = "white", cex = 2)
  text(pos * 1.11, labels = labels, cex = .75)
  legend("bottom", legend = c("A", "E", "I", "X"), col = c("#0a625a", "#215880", "grey55", "#9b343c"),
         lty = c(1,1,1,2), horiz = TRUE, bty = "n", inset = .015)
}
