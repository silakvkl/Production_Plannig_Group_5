sources <- c("data_validation", "analysis_validation", "analysis_tables", "facility_location_models",
             "facility_location_allocation", "facility_location_examples", "facility_location_views")
for (name in sources) source(file.path("R", paste0(name, ".R")), encoding = "UTF-8")
equal <- function(actual, expected, tolerance = 1e-6) {
  stopifnot(isTRUE(all.equal(as.numeric(actual), as.numeric(expected), tolerance = tolerance)))
}
run <- function(key) location_result(key, location_example(key))
site_rows <- location_example_points

rating <- run("factor_rating")$tables[[1L]]
stopifnot(rating$Site[1L] == "Ronald's Playhouse")
equal(rating$Score, c(6.8, 6.5, 5.9))
factors <- analysis_read_csv_text(location_example("factor_rating")$ratings)
factors$weight <- as.numeric(factors$weight) * 100
equal(location_factor_rating(factors)$ranking$Score, rating$Score)
factors$weight[1L] <- 9
stopifnot(!is.null(analysis_attempt(function() location_factor_rating(factors))$error))
single <- location_factor_rating(data.frame(factor = "Weight", weight = 100, One = 7, Two = 6))
equal(single$ranking$Score, c(7, 6))

break_even <- run("break_even")
equal(break_even$tables[[1L]]$Total_cost, c(150000,160000,180000))
equal(break_even$tables[[2L]]$Lower_volume, c(0,1000,2500))
stopifnot(identical(break_even$tables[[2L]]$Lowest_cost_sites_inside_interval, c("Akron", "Bowling Green", "Chicago")))
parallel <- data.frame(site = c("A","B","C"), fixed_cost = c(10,20,10), variable_cost = c(1,1,1))
parallel_answer <- location_break_even(parallel, 0)
stopifnot(!parallel_answer$costs$Wins_in_an_interval[parallel_answer$costs$Site == "B"],
          all(parallel_answer$costs$Best_at_selected_volume[parallel_answer$costs$Site %in% c("A","C")]))
stopifnot(nrow(location_break_even(parallel[1, ], 10)$pairs) == 0L)

distance <- run("distance_measures")$tables[[1L]]
equal(distance$Distance, c(sqrt(6100),110,60))
load <- run("load_distance")$tables[[1L]]
stopifnot(load$Candidate[1L] == "Lima")
equal(load$Score, sort(c(810,920,660,690,590)))
cities <- location_points(site_rows("cities"))
straight <- location_load_distance(cities, cities[5L, ], "Euclidean")
equal(straight$ranking$Score, sum(c(15*sqrt(8),20*sqrt(53),30*sqrt(17),25*sqrt(32))))
gravity <- run("gravity")$tables[[1L]]
equal(c(gravity$X, gravity$Y), c(7504,5572)/607)
squared <- run("squared_gravity")$tables[[1L]]
equal(c(squared$X, squared$Y), c(1555,2198)/204)
equal(squared$Weighted_squared_distance, 48339 - (1555^2 + 2198^2)/204)

rect <- run("rectilinear")$tables[[1L]]
equal(c(rect$X, rect$Y, rect$Total_weighted_distance), c(5,4,105))
interval <- location_weighted_median(data.frame(Site = c("A","B","Unused"), X = c(5,20,10), Y = c(10,30,15), Weight = c(1,1,0)))
equal(interval$x$range, c(5,20))
equal(interval$y$range, c(10,30))
equal(interval$cost, 35)

weisz <- run("euclidean")
equal(c(weisz$tables[[1L]]$To_x[1L],weisz$tables[[1L]]$To_y[1L]), c(7.895,11.431), .0002)
last <- tail(weisz$tables[[1L]], 1L)
equal(c(last$To_x,last$To_y), c(8.621,11.907), .0002)
equal(last$After, 1427.8, .0001)
stopifnot(all(weisz$tables[[1L]]$Improvement > -1e-8))
hit <- data.frame(Site = c("A","B","C","D"), X = c(0,0,1,-1), Y = 0, Weight = c(2,2,1,1))
at_optimum <- location_weiszfeld(hit, 1e-7, 100)
stopifnot(at_optimum$convergence, at_optimum$trace$Update[1L] == "Coincident optimum")
hit <- data.frame(Site = c("A","B","C"), X = c(0,1,-3), Y = 0, Weight = c(1,3,1))
modified <- location_weiszfeld(hit, 1e-7, 200)
stopifnot(modified$trace$Update[1L] == "Modified Weiszfeld", modified$convergence)
equal(modified$point, c(1,0))
stopifnot(!location_weiszfeld(hit, 1e-12, 1)$convergence)

mm <- run("minimax")
equal(mm$tables[[1L]]$X, c(12,1.5))
equal(mm$tables[[1L]]$Y, c(5,15.5))
equal(mm$tables[[1L]]$Maximum_distance, c(17,17))
contour <- run("contours")$tables[[1L]]
equal(contour$Cost, c(132,115,114))
stopifnot(identical(contour$Cost_region, c("Above 115","On 115","Below 115")))

mip <- run("allocation")
equal(mip$tables[[5L]]$Value[5L], 56500)
stopifnot(mip$tables[[1L]]$Facility[mip$tables[[1L]]$Open] == "Seattle")
equal(sum(mip$tables[[3L]]$Unfilled_demand), 200)
example <- location_example("allocation")
example$demand_rule <- "Full demand"
stopifnot(!is.null(analysis_attempt(function() location_result("allocation", example))$error))
example$count <- 2
full <- location_result("allocation", example)
equal(full$tables[[5L]]$Value[3L], 7800)
stopifnot(all(full$tables[[3L]]$Unfilled_demand == 0), sum(full$tables[[1L]]$Open) == 2L)

for (key in c("factor_rating","break_even","distance_measures","load_distance","gravity","rectilinear","euclidean","minimax","squared_gravity","contours")) {
  tmp <- tempfile(fileext = ".pdf")
  grDevices::pdf(tmp)
  run(key)$plots[[1L]]()
  grDevices::dev.off()
  unlink(tmp)
}
cat("Facility Location course examples, coincident Weiszfeld cases, and both allocation policies passed.\n")
