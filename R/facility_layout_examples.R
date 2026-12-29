layout_example_matrix <- function(labels, values, columns = labels) {
  matrix(values, nrow = length(labels), byrow = TRUE, dimnames = list(labels, columns))
}

layout_example_pairs <- function(labels, ratings, reasons = NULL) {
  indices <- t(utils::combn(seq_along(labels), 2))
  data.frame(from = labels[indices[, 1L]], to = labels[indices[, 2L]], rating = ratings,
             reason = if (is.null(reasons)) "" else reasons)
}

layout_example_rectangles <- function(department, x, y, width, height) {
  data.frame(department = department, x = x, y = y, width = width, height = height)
}

layout_examples <- function(key) {
  csv <- analysis_write_csv_text
  matrix_csv <- function(matrix) csv(analysis_matrix_rows(matrix, "entity"))
  d <- c("A", "B", "C", "D")
  flow <- layout_example_matrix(d, c(0,2,7,4, 3,0,5,5, 6,7,0,3, 8,2,3,0))
  meat <- c("Cooking burgers", "Cooking fries", "Packing and storing",
            "Drink dispensers", "Counter service", "Drive-up service")
  meat_ratings <- c("X","I","U","U","U", "I","U","U","U", "O","E","E", "A","A", "O")
  meat_reasons <- c("Keep the grill away from hot cooking oil", rep("", 14))
  seven <- paste0("D", 1:7)
  seven_pairs <- layout_example_pairs(seven, c(
    "E","O","I","O","U","U", "U","E","I","I","U", "U","U","O","U", "I","U","U", "A","I", "E"
  ))
  switch(key,
    from_to = {
      labels <- c("Saws", "Milling", "Punch press", "Drills", "Lathes", "Sanders")
      trips <- layout_example_matrix(labels, c(0,43,26,14,40,0, 0,0,75,60,0,23, 0,0,0,0,45,16,
                                               0,22,0,0,28,0, 0,45,0,30,0,60, 0,12,0,0,0,0))
      distance <- layout_example_matrix(labels, c(0,18,40,30,65,24, 18,0,38,75,16,30, 40,38,0,22,38,12,
                                                  30,75,22,0,50,46, 65,16,38,50,0,60, 24,30,12,46,60,0))
      list(flow = matrix_csv(trips), distance = matrix_csv(distance), rate = .2)
    },
    rel = list(pairs = csv(layout_example_pairs(meat, meat_ratings, meat_reasons))),
    routings = list(departments = "A, B, C, D, E",
                    routes = csv(data.frame(part = c("1","2","3"), quantity = c(30,12,7), factor = c(1,1,2),
                                            route = c("A>C>B>D>E","A>B>D>E","A>C>D>B>E")))),
    roc = list(matrix = matrix_csv(t(layout_example_matrix(paste0("P", 1:4),
                  c(1,0,1,0, 0,1,0,1, 1,0,1,0, 0,1,0,1), paste0("M", 1:4)))), row_ends = "", col_ends = ""),
    hungarian = list(matrix = matrix_csv(layout_example_matrix(c("Punch press","Grinder","Lathe","Welder"),
                        c(94,13,62,71, 62,19,84,96, 75,88,18,80, 11,Inf,81,21), d))),
    craft = list(flow = matrix_csv(flow),
                 centers = csv(data.frame(department = d, x = c(30,80,20,70), y = c(35,35,10,10)))),
    geometric_craft = {
      start <- layout_example_rectangles(d, c(0,60,0,40), c(20,20,0,0), c(60,40,40,60), c(30,30,20,20))
      layout_one <- layout_example_rectangles(c("A","A","B","C","D"), c(0,40,60,0,40),
                                             c(0,20,20,30,0), c(40,20,40,40,60), c(30,30,30,20,20))
      layout_two <- layout_example_rectangles(d, c(40,0,0,40), c(20,0,30,0), c(60,40,40,60), c(30,30,20,20))
      list(flow = matrix_csv(flow), rectangles = csv(start), redraws = csv(rbind(cbind(iteration = 1L, layout_one),
            cbind(iteration = 2L, layout_two))), building_width = 100, building_height = 50, rate = 1, rates = "")
    },
    qap = list(flow = matrix_csv(layout_example_matrix(d[1:3], c(0,4,0, 3,0,1, 2,0,0))),
               distance = matrix_csv(layout_example_matrix(c("L1","L2","L3"), c(0,1,4, 1,0,3, 4,3,0)))),
    aldep = list(pairs = csv(layout_example_pairs(d[1:2], "A")), area = csv(data.frame(department = d[1:2], area = c(14,8))),
                 columns = 6, rows = 6, sweep = 2, trials = 1, seed = "", sequence = "A, B", fallback = ""),
    corelap = list(pairs = csv(layout_example_pairs(meat, meat_ratings, meat_reasons)),
                   area = csv(data.frame(department = meat, area = c(2,2,4,3,4,3))),
                   priority = paste(meat, collapse = ", "), positions = ""),
    block = {
      before <- layout_example_rectangles(seven, c(6,18,0,26,24,12,0), c(1,1,1,1,0,0,0), c(12,8,6,12,8,12,12), 1)
      after <- layout_example_rectangles(seven, c(0,12,0,6,18,20,26), c(1,1,0,0,0,1,0), c(12,8,6,12,8,12,12), 1)
      list(pairs = csv(seven_pairs), priority = "", first_layout = csv(before), second_layout = csv(after),
           building_width = 38, building_height = 2)
    },
    fms = list(machines = csv(data.frame(machine = c("Mill", "Drill", "Lathe", "Grinder"),
                                  processing_rate = c(24,12,10,10), visits = c(2,1,2,0))))
  )
}

layout_example_note <- function(key) {
  switch(key,
    from_to = "Course example. Week Facility Layout, PDF pages 9–11.",
    rel = "Meat Me example. Week Facility Layout, PDF page 8.",
    routings = "Course routing example. Week Facility Layout, PDF pages 12–13.",
    roc = "Course example shown with machines as rows. Week Facility Layout, PDF pages 23–24.",
    hungarian = "Melder assignment. Week Facility Layout, PDF pages 27–36.",
    craft = "Assignment 4 centroid exchange applied to the initial flows and centroids on PDF pages 42–43.",
    geometric_craft = "CRAFT Example 10.4. Initial layout and two redraws from Week Facility Layout, PDF pages 42–48.",
    qap = "Synthetic example. Three departments and three sites illustrate the slide's quadratic objective.",
    aldep = "Course sweep example. PDF page 50 gives the 14 and 8 squares and the order A then B. The A relationship is an illustrative scoring input.",
    corelap = "The REL codes use the Meat Me diagram on PDF page 8. The example areas and tie priorities are illustrative. Enter placing ratings to rank candidate positions.",
    block = "Relationship and block-layout examples. Week Facility Layout, PDF pages 52–56.",
    fms = "Synthetic example. Processing rates and visits illustrate the bottleneck definition on PDF page 61."
  )
}
