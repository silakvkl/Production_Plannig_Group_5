dataset_upload_controls <- function(ns, prefix = "") {
  tagList(
    fileInput(ns(paste0(prefix, "file")), "CSV or Excel workbook", accept = c(".csv", ".xlsx"),
              buttonLabel = "Browse", width = "100%"),
    uiOutput(ns(paste0(prefix, "worksheet_input"))),
    uiOutput(ns(paste0(prefix, "upload_message")))
  )
}

dataset_sample_controls <- function(ns, prefix = "") {
  tagList(
    selectInput(ns(paste0(prefix, "sample_name")), "Sample dataset", sample_demand_choices, selectize = FALSE),
    actionButton(ns(paste0(prefix, "load_sample")), "Load Sample", class = "btn-primary"),
    uiOutput(ns(paste0(prefix, "sample_message")))
  )
}

dataset_guidance <- function(rows) {
  columns <- analysis_suggest_columns(rows, c("period", "demand", "days"), "period", guess_demand = FALSE)
  demand <- gsub("[^a-z0-9]", "", tolower(columns[["demand"]]))
  if (is.na(demand) || is.na(columns[["period"]])) {
    return(section_card("Method Suggestions",
      p("For a demand analysis, open Forecasting or Aggregate Planning and select the input columns in the module.")))
  }
  use_data <- p("Open the import section in the module, choose Use current dataset, and select Use This Data.")
  forecasting <- NULL
  if (demand == "demand") {
    forecasting <- analysis_attempt(function() forecast_first_look(analysis_mapped_rows(rows, columns[c("period", "demand")])))
  }
  planning <- NULL
  if (!is.na(columns[["days"]])) {
    planning <- analysis_attempt(function() aggregate_first_look(analysis_mapped_rows(rows, columns)))
  }
  section_card("Method Suggestions",
    if (!is.null(forecasting)) div(
      tags$h3(class = "h6", "Forecasting"),
      forecast_first_look_ui(forecasting, if (is.null(forecasting$error)) {
        route_button(paste0("forecasting__", forecasting$method), "Open Forecasting")
      })),
    if (!is.null(planning)) div(
      tags$h3(class = "h6 mt-3", "Aggregate Planning"),
      aggregate_first_look_ui(planning, if (is.null(planning$error)) {
        route_button(paste0("aggregate_planning__", planning$method), "Open Aggregate Planning")
      })) else if (demand != "demand") p("For an aggregate plan, include a Working Days column with the demand forecast."),
    if ((!is.null(forecasting) && is.null(forecasting$error)) || (!is.null(planning) && is.null(planning$error))) {
      div(class = "mt-2", use_data)
    })
}

data_management_ui <- function(id, entry) {
  ns <- NS(id)
  list(bslib::nav_panel(
    entry$title, value = id,
    page_heading("Data", "Upload a CSV or Excel workbook, or load a synthetic sample."),
    div(class = "dashboard-data mb-3",
      section_card("Upload Data", dataset_upload_controls(ns)),
      section_card("Sample Data", dataset_sample_controls(ns))),
    section_card("Current Dataset", uiOutput(ns("upload_summary")),
      div(class = "work-actions", actionButton(ns("clear"), "Clear Dataset", class = "btn-outline-danger"))),
    uiOutput(ns("guidance")),
    uiOutput(ns("preview_sections"))
  ))
}

data_management_server <- function(id, entry) {
  moduleServer(id, function(input, output, session) {
    state <- reactiveVal(list(dataset = NULL, revision = 0L))
    pending <- reactiveVal(NULL)
    upload_message <- reactiveVal(NULL)
    sample_message <- reactiveVal(NULL)

    replace_dataset <- function(dataset = NULL) {
      state(list(dataset = dataset, revision = isolate(state()$revision) + 1L))
      sample_message(NULL)
      upload_message(NULL)
    }

    import_file <- function(file, type, sheet = NULL) {
      rows <- read_dataset(file$datapath, type, sheet)
      list(rows = rows, name = file$name, sheet = sheet, source = "Uploaded file")
    }

    handle_upload <- function(file) {
      pending(NULL)
      upload_message(NULL)
      tryCatch({
        type <- upload_type(file)
        if (type == "csv") {
          replace_dataset(import_file(file, type))
          upload_message(notice("Dataset loaded.", "success"))
        } else {
          sheets <- excel_sheets(file$datapath)
          if (!length(sheets)) stop_data("The workbook does not contain any worksheets.")
          pending(list(file = file, sheets = sheets))
        }
      }, ppc_data_error = function(e) upload_message(notice(conditionMessage(e), "error")))
    }

    load_worksheet <- function(sheet) {
      workbook <- req(pending())
      req(sheet %in% workbook$sheets)
      tryCatch({
        replace_dataset(import_file(workbook$file, "xlsx", sheet))
        upload_message(notice("Worksheet loaded.", "success"))
      }, ppc_data_error = function(e) upload_message(notice(conditionMessage(e), "error")))
    }

    load_sample <- function(key) {
      tryCatch({
        rows <- sample_demand_rows(key)
        pending(NULL)
        name <- names(sample_demand_choices)[match(key, sample_demand_choices)]
        replace_dataset(list(rows = rows, name = name, sheet = NULL, source = "Synthetic sample"))
        sample_message(notice("Sample loaded.", "success"))
      }, ppc_data_error = function(e) sample_message(notice(conditionMessage(e), "error")))
    }

    for (prefix in c("", "dashboard_")) {
      local({
        control_prefix <- prefix
        observeEvent(input[[paste0(control_prefix, "file")]], {
          handle_upload(input[[paste0(control_prefix, "file")]])
        })
        output[[paste0(control_prefix, "worksheet_input")]] <- renderUI({
          workbook <- pending()
          if (is.null(workbook)) return(NULL)
          tagList(
            selectInput(session$ns(paste0(control_prefix, "sheet")), "Excel worksheet", workbook$sheets, selectize = FALSE),
            actionButton(session$ns(paste0(control_prefix, "load_workbook")), "Load Worksheet", class = "btn-primary")
          )
        })
        output[[paste0(control_prefix, "upload_message")]] <- renderUI(upload_message())
        output[[paste0(control_prefix, "sample_message")]] <- renderUI(sample_message())
        observeEvent(input[[paste0(control_prefix, "load_workbook")]], {
          load_worksheet(input[[paste0(control_prefix, "sheet")]])
        })
        observeEvent(input[[paste0(control_prefix, "load_sample")]], {
          load_sample(req(input[[paste0(control_prefix, "sample_name")]]))
        })
      })
    }

    observeEvent(input$clear, {
      pending(NULL)
      replace_dataset()
      session$sendCustomMessage("reset-dataset-file", session$ns("file"))
      session$sendCustomMessage("reset-dataset-file", session$ns("dashboard_file"))
      upload_message(notice("Dataset cleared.", "success"))
    })

    output$upload_summary <- renderUI({
      dataset <- state()$dataset
      if (is.null(dataset)) return(empty_dataset())
      rows <- dataset$rows
      missing <- sum(column_metadata(rows)[["Missing values"]])
      div(class = "dataset-summary",
        div(tags$strong(class = "break-text", dataset_name(dataset)), p(dataset$source)),
        tags$dl(div(tags$dt("Rows"), tags$dd(nrow(rows))),
                div(tags$dt("Columns"), tags$dd(ncol(rows))),
                div(tags$dt("Missing values"), tags$dd(missing))))
    })

    guidance <- reactive(dataset_guidance(req(state()$dataset)$rows))
    output$guidance <- renderUI(guidance())
    output$dashboard_guidance <- renderUI(guidance())

    output$preview_sections <- renderUI({
      dataset <- req(state()$dataset)
      section_card("Data Preview",
        p(sprintf("Showing the first %s of %s rows.", min(100L, nrow(dataset$rows)), nrow(dataset$rows))),
        DT::DTOutput(session$ns("preview")),
        tags$details(tags$summary("Check Columns and Missing Values"), DT::DTOutput(session$ns("columns"))))
    })
    output$preview <- DT::renderDT(analysis_table(preview_rows(req(state()$dataset)$rows)), server = FALSE)
    output$columns <- DT::renderDT(analysis_table(column_metadata(req(state()$dataset)$rows)), server = FALSE)

    reactive(state())
  })
}
