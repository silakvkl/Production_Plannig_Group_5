location_example_points <- function(key) {
  switch(key,
    cities = data.frame(site = c("Cincinnati","Dayton","Cleveland","Toledo","Lima"),
                        x = c(11,6,14,9,13), y = c(6,10,12,12,8), weight = c(15,20,30,25,40)),
    gravity = data.frame(site = c("Three Rivers","Fort Wayne","Columbus","Ashland","Kingsport","Akron","Wheeling","Roanoke"),
                         x = c(7,8,11,11,12,13,14,15), y = c(13,12,10,7,4,11,10,5),
                         weight = c(5,92,70,35,9,227,16,153)),
    suppliers = data.frame(site = paste0("Supplier ", 1:5), x = c(1,5,2,4,8), y = c(1,2,8,4,6), weight = c(5,6,2,4,8)),
    university = data.frame(site = c("Business","Education","Engineering","Humanities","Law","Science"),
                            x = c(5,8,0,6,14,10), y = c(13,18,0,3,20,12), weight = c(31,28,19,53,32,41))
  )
}

location_example <- function(key) {
  csv <- analysis_write_csv_text
  sites <- location_example_points
  switch(key,
    factor_rating = {
      rows <- data.frame(factor = c("Material supply","Quality of life","Mild climate","Labor skills"),
        weight = c(.1,.2,.3,.4), check.names = FALSE)
      rows[["The Neighborhood"]] <- c(5,9,10,3)
      rows[["Sesame Street"]] <- c(9,8,6,4)
      rows[["Ronald's Playhouse"]] <- c(8,4,8,7)
      list(ratings = csv(rows))
    },
    break_even = list(sites = csv(data.frame(site = c("Akron","Bowling Green","Chicago"),
                         fixed_cost = c(30000,60000,110000), variable_cost = c(75,45,25))), volume = 2000),
    distance_measures = list(from_x = 20, from_y = 10, to_x = 80, to_y = 60),
    load_distance = list(points = csv(sites("cities")), candidates = csv(sites("cities")[1:3]), metric = "Rectilinear"),
    gravity = list(points = csv(sites("gravity"))),
    rectilinear = list(points = csv(sites("suppliers"))),
    euclidean = list(points = csv(sites("university")), tolerance = .000001, max_iterations = 300),
    minimax = list(points = csv(sites("university")[1:3])),
    squared_gravity = list(points = csv(sites("university"))),
    contours = list(points = csv(sites("suppliers")), levels = "115",
                    candidates = csv(data.frame(site = c("O5","O6","O7"), x = c(8,5,4), y = c(4,6,2)))),
    allocation = {
      sites <- data.frame(facility = c("Denver","Seattle","St. Louis"), capacity = c(400,700,600), fixed_cost = 0)
      customers <- data.frame(customer = c("Los Angeles","Topeka","New York"), demand = c(300,100,500), unit_price = 100)
      costs <- data.frame(facility = rep(sites$facility, each = 3), customer = rep(customers$customer, 3),
                          unit_cost = c(10,5,17,11,18,28,18,3,9))
      list(facilities = csv(sites), customers = csv(customers), costs = csv(costs), count = 1,
           opening_rule = "Exactly", demand_rule = "Partial sales")
    }
  )
}

location_example_source <- function(key) {
  switch(key, factor_rating = "Cookie factory example, PDF page 8.",
    break_even = "AC Delco example, PDF pages 20–21.", distance_measures = "Distance example, PDF page 11.",
    load_distance = "Five-city example, PDF pages 13–14.", gravity = "Customer-load example, PDF page 17.",
    rectilinear = "Five suppliers, PDF pages 28–29.", euclidean = "University example, PDF pages 42–44.",
    minimax = "University minimax example, PDF pages 39–40.", squared_gravity = "University squared-distance example, PDF page 42.",
    contours = "Cost-115 contour for the five suppliers, PDF pages 28–29 and 31–36.",
    allocation = "One-plant profit example, PDF pages 49–50. Transport costs reduce the 100 unit selling price.")
}
