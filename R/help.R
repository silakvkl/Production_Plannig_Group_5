help_ui <- function(id, entry) {
  list(bslib::nav_panel(
    entry$title, value = id,
    page_heading("User Guide"),
    section_card("Prepare Data",
      tags$ol(
        tags$li("Upload a CSV or Excel workbook, or load a sample in the planning module."),
        tags$li("For Excel, select the worksheet before loading."),
        tags$li("Review the input table. When needed, choose which file columns contain the demand, periods or working days.")
      ),
      route_button("data", "Open Data")
    ),
    section_card("Run an Analysis",
      p("Expand a planning module in the sidebar and open a method. Forecasting and Aggregate Planning include the choice to run that method or compare methods within the workspace."),
      p("Review results and calculations below the inputs. Use the download controls to save results.")
    )
  ))
}
