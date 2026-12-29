dashboard_ui <- function(id, entry, registry) {
  ns <- NS(id)
  data_ns <- NS("data")
  modules <- Filter(function(item) item$category == "Planning modules", registry)
  list(bslib::nav_panel(
    entry$title, value = entry$id,
    div(
      class = "dashboard-intro",
      div(
        class = "welcome-panel",
        p(class = "eyebrow", "Production Planning & Control"),
        tags$h1(app_name, tabindex = "-1"),
        p(class = "welcome-copy", "Data-driven production planning, forecasting and operational decision-making.")
      ),
      div(
        class = "dataset-panel",
        span(class = "tile-icon", app_icon("database")),
        tags$h2("Current Dataset"),
        uiOutput(ns("dataset")),
        route_button("data", "Open Data Preview", "text-route", app_icon("arrow-right", ".9rem"))
      )
    ),
    div(
      class = "dashboard-data",
      section_card(
        "Upload Your Data",
        p("Choose a CSV file or Excel workbook up to 20 MiB."),
        dataset_upload_controls(data_ns, "dashboard_")
      ),
      section_card(
        "Use Sample Data",
        dataset_sample_controls(data_ns, "dashboard_")
      )
    ),
    uiOutput(data_ns("dashboard_guidance")),
    div(
      class = "dashboard-section-heading",
      tags$h2("Planning Modules")
    ),
    div(
      class = "module-grid",
      lapply(modules, function(item) {
        route_button(
          item$landing,
          span(
            class = "tile-top",
            span(class = "tile-icon", app_icon(item$icon, "1.25rem"))
          ),
          "module-tile",
          span(class = "tile-title", item$title),
          span(class = "tile-description", item$description),
          span(class = "tile-link", if (item$status == "Available") "Open Module" else "View Methods",
               app_icon("arrow-right", ".9rem"))
        )
      })
    )
  ))
}

dashboard_server <- function(id, data, entry) {
  moduleServer(id, function(input, output, session) {
    output$dataset <- renderUI({
      dataset <- data()$dataset
      if (is.null(dataset)) {
        return(tagList(tags$strong("No dataset uploaded"), p("Upload a file or start with an included sample.")))
      }
      tagList(
        tags$strong(class = "break-text", dataset_name(dataset)),
        p(sprintf("%s observations / %s columns", nrow(dataset$rows), ncol(dataset$rows)))
      )
    })
  })
}
