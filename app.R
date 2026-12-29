library(shiny)

options(shiny.maxRequestSize = 20 * 1024^2)

# Shiny loads the modules from R/ before evaluating this file.
registry <- list(
  module_entry(
    "dashboard", "Dashboard", "grid", "Workspace", 1,
    function(id, entry) dashboard_ui(id, entry, registry), dashboard_server
  ),
  module_entry(
    "data", "Data", "database", "Workspace", 2,
    data_management_ui, data_management_server
  ),
  module_entry(
    "forecasting", "Forecasting", "graph-up", "Planning modules", 10,
    forecasting_ui, forecasting_server,
    "Estimate future demand from historical patterns and compare forecasting methods.",
    data_requirements = "Historical demand in time order, with optional periods or dates.",
    submodules = analysis_method_groups(forecast_method_choices()), landing = "moving_average",
    module_number = "01", available_methods = unname(forecast_names)
  ),
  module_entry(
    "aggregate_planning", "Aggregate Planning", "calendar3", "Planning modules", 20,
    aggregate_planning_ui, aggregate_planning_server,
    "Balance demand, workforce and production capacity across the planning horizon.",
    data_requirements = "Period names, demand forecasts, working days, costs and plant parameters.",
    submodules = analysis_method_groups(aggregate_method_choices()), landing = "chase",
    module_number = "02", available_methods = unname(aggregate_names)
  ),
  module_entry(
    "facility_layout", "Facility Layout", "bounding-box", "Planning modules", 30,
    facility_layout_ui, facility_layout_server,
    "Evaluate department arrangements, machine assignments and material movement costs.",
    data_requirements = "Department pairs, flows, distances, assignment costs, centroids or department rectangles depending on the method.",
    submodules = list(
      "General" = c(overview = "Methods"),
      "Flow Analysis" = c(from_to = "From-to Chart", rel = "Activity Relationship Chart", routings = "From-to Chart from Routings",
                          patterns = "Flow Patterns"),
      "Layout Types and Group Technology" = c(types = "Layout Types", roc = "Rank Order Clustering"),
      "Assignments and Exchanges" = c(hungarian = "Assignment Model \u2014 Hungarian Method", craft = "Pairwise Centroid Exchange",
                                      geometric_craft = "Geometric CRAFT", qap = "Quadratic Assignment"),
      "Construction and Relationships" = c(aldep = "ALDEP", corelap = "CORELAP", block = "Relationship Diagram and Block Scoring",
                                            computerized = "COFAD and PLANET"),
      "Flexible Manufacturing" = c(fms = "FMS Bottleneck")
    ), landing = "overview", module_number = "03", available_methods = c("From-to Chart", "REL", "Rank Order Clustering", "Hungarian Method",
      "Pairwise Exchange", "Geometric CRAFT", "QAP", "ALDEP", "CORELAP", "Block Layout Scoring", "FMS Bottleneck")
  ),
  module_entry(
    "facility_location", "Facility Location", "geo-alt", "Planning modules", 40,
    facility_location_ui, facility_location_server,
    "Compare candidate sites using costs, location factors and transport distances.",
    data_requirements = "Candidate sites, factor scores, costs, coordinates, loads, capacities or customer demands depending on the method.",
    submodules = list(
      "General" = c(overview = "Methods"),
      "Candidate Comparison" = c(factor_rating = "Weighted Factor Rating", break_even = "Break-Even Analysis",
                                distance_measures = "Distance Measures", load_distance = "Load-Distance Method"),
      "Single-Facility Location" = c(gravity = "Centre of Gravity", rectilinear = "Rectilinear Minisum \u2014 Weighted Median",
                                    euclidean = "Euclidean Minisum \u2014 Weiszfeld Method", minimax = "Rectilinear Minimax",
                                    squared_gravity = "Squared-Distance Gravity", contours = "Iso-Cost Contours"),
      "Additional Location Models" = c(allocation = "Facility Location-Allocation", location_context = "Planar, Network and International Topics")
    ), landing = "overview", module_number = "04", available_methods = c("Weighted Factor Rating", "Break-Even Analysis", "Load-Distance",
      "Centre of Gravity", "Weighted Median", "Weiszfeld", "Rectilinear Minimax", "Iso-Cost Contours", "Location-Allocation")
  ),
  module_entry(
    "inventory_planning", "Inventory Planning", "boxes", "Planning modules", 50,
    inventory_planning_ui, inventory_planning_server,
    "Classify inventory and decide how much to order or produce, when to reorder, and what the policy costs.",
    data_requirements = "Annual demand, ordering and holding costs, lead times, production rates, price tiers or period demand distributions.",
    submodules = list(
      "General" = c(overview = "Methods"),
      "Inventory Methods" = c(abc = "ABC Analysis", eoq = "EOQ and Reorder Point", epq = "Economic Production Quantity",
                              all_units = "All-Units Quantity Discount", newsvendor = "Single-Period Newsvendor")
    ), landing = "overview", module_number = "05", available_methods = c("ABC Analysis", "EOQ and Reorder Point", "EPQ",
      "All-Units Quantity Discount", "Newsvendor")
  ),
  module_entry(
    "help", "User Guide", "question-circle", "Support", 90, help_ui
  )
)

registry <- registry[order(vapply(registry, function(entry) entry$order, numeric(1)))]
names(registry) <- vapply(registry, function(entry) entry$id, character(1))
routes <- do.call(c, unname(lapply(registry, module_routes)))
panels <- unlist(lapply(registry, function(entry) entry$ui(entry$id, entry)), recursive = FALSE)

ui <- bslib::page_fluid(
  title = app_name,
  lang = "en",
  theme = bslib::bs_theme(
    version = 5, bg = "#f5f5f5", fg = "#171717", primary = "#0a625a",
    success = "#236545", info = "#215880", warning = "#795013", danger = "#9b343c",
    base_font = bslib::font_collection("Segoe UI", "system-ui", "sans-serif")
  ),
  tags$head(
    tags$link(rel = "stylesheet", href = "styles.css"),
    tags$script(src = "navigation.js", defer = NA)
  ),
  div(
    id = "workspace", class = "workspace",
    workspace_sidebar(registry),
    div(
      class = "workspace-body",
      workspace_header(),
      tags$main(
        id = "workspace_content", class = "workspace-content",
        do.call(bslib::navset_hidden, c(unname(panels), list(id = "page", selected = "dashboard"))),
        analysis_workspace(registry[["forecasting"]], forecasting_workspace_ui("forecasting")),
        analysis_workspace(registry[["aggregate_planning"]], aggregate_planning_workspace_ui("aggregate_planning"))
      )
    )
  )
)

server <- function(input, output, session) {
  data_entry <- registry[["data"]]
  data <- data_entry$server(data_entry$id, data_entry)
  open_page <- function(page) {
    if (length(page) == 1L && page %in% names(routes)) bslib::nav_select("page", page, session = session)
  }
  flow <- list(transfer = reactiveVal(NULL), page = reactive(input$page), open_page = open_page)

  for (entry in registry) {
    if (entry$id %in% c("forecasting", "aggregate_planning")) {
      entry$server(entry$id, data, entry, flow)
    } else if (entry$id != data_entry$id && !is.null(entry$server)) {
      entry$server(entry$id, data, entry)
    }
  }

  observeEvent(input$navigate, open_page(input$navigate))

  output$active_page <- renderText({
    page <- input$page
    if (is.null(page) || !page %in% names(routes)) return("Dashboard")
    entry <- registry[[strsplit(page, "__", fixed = TRUE)[[1]][1]]]
    label <- routes[[page]]
    if (is.null(entry$submodules)) return(label)
    if (endsWith(page, "__overview")) return(entry$title)
    paste(entry$title, label, sep = " / ")
  })

  output$dataset_status <- renderUI({
    dataset <- data()$dataset
    if (is.null(dataset)) {
      return(span(class = "dataset-chip", app_icon("database", ".96rem"), span("No dataset uploaded")))
    }
    label <- paste0("Active dataset: ", dataset_name(dataset), " | ", nrow(dataset$rows), " observations")
    span(class = "dataset-chip has-data", title = label, app_icon("database-check", ".96rem"), span(label))
  })
}

shinyApp(ui, server)
