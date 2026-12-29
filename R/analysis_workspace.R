analysis_panels <- function(id, entry, pages) {
  labels <- unlist(entry$submodules, use.names = FALSE)
  keys <- unlist(lapply(entry$submodules, names), use.names = FALSE)
  lapply(seq_along(keys), function(i) {
    key <- keys[i]
    bslib::nav_panel(
      labels[i], value = paste(id, key, sep = "__"),
      page_heading(if (key == "overview") entry$title else labels[i],
                   if (key == "overview") entry$description, entry$title),
      pages[[key]]
    )
  })
}

analysis_method_groups <- function(choices) {
  lapply(choices, function(group) setNames(names(group), group))
}

analysis_workspace <- function(entry, content) {
  # Keep editable tables and inputs mounted across methods in the same module.
  condition <- sprintf("typeof input.page === 'string' && input.page.startsWith('%s__')", entry$id)
  conditionalPanel(condition, role = "region", `aria-label` = entry$title, content)
}

analysis_method_navigation <- function(input, session, entry, flow) {
  routes <- names(module_routes(entry))
  prefix <- paste0(entry$id, "__")
  observeEvent(flow$page(), {
    page <- flow$page()
    if (!page %in% routes) return()
    method <- substring(page, nchar(prefix) + 1L)
    if (!identical(input$method, method)) updateSelectInput(session, "method", selected = method)
    if (!identical(input$selection, "Manual")) updateSelectInput(session, "selection", selected = "Manual")
  })
  observeEvent(input$method, {
    page <- flow$page()
    target <- paste0(prefix, input$method)
    if (isTRUE(page %in% routes) && target %in% routes && target != page && identical(input$selection, "Manual")) {
      flow$open_page(target)
    }
  }, ignoreInit = TRUE)
}

analysis_table <- function(rows, selection = "none", editable = FALSE) {
  enter <- if (isTRUE(editable)) DT::JS(
    "table.on('keydown', 'tbody td input', function(event) { if (event.key === 'Enter') this.blur(); });"
  ) else DT::JS(" ")
  DT::datatable(rows, rownames = FALSE, escape = TRUE, selection = selection, editable = editable, callback = enter,
                options = list(scrollX = TRUE, pageLength = 10, lengthChange = FALSE))
}

analysis_editor_ui <- function(id, help) {
  ns <- NS(id)
  tagList(
    p(help),
    DT::DTOutput(ns("rows"), fill = FALSE),
    div(class = "work-actions",
        actionButton(ns("add"), "Add Row"),
        selectInput(ns("remove_index"), "Row to remove", choices = c("Choose a row" = ""), selectize = FALSE),
        actionButton(ns("remove"), "Remove Selected Row")),
    uiOutput(ns("message"))
  )
}

analysis_editor_server <- function(id, initial) {
  moduleServer(id, function(input, output, session) {
    character_frame <- function(rows) {
      if (is.null(rows)) return(initial)
      rows[] <- lapply(rows, as.character)
      rows
    }
    state <- reactiveVal(character_frame(initial))
    output$rows <- DT::renderDT(analysis_table(state(), editable = TRUE), server = FALSE)
    observe({
      rows <- state()
      i <- seq_len(nrow(rows))
      labels <- if (length(i)) paste0(i, ifelse(is.na(rows[[1]]) | !nzchar(rows[[1]]), "", paste(" /", rows[[1]]))) else character()
      updateSelectInput(session, "remove_index", choices = c("Choose a row" = "", setNames(i, labels)), selected = "")
    })
    observeEvent(input$rows_cell_edit, {
      info <- input$rows_cell_edit
      rows <- state()
      if (info$row >= 1L && info$row <= nrow(rows) && info$col < ncol(rows)) {
        rows[info$row, info$col + 1L] <- info$value
        state(rows)
      }
    })
    observeEvent(input$add, {
      rows <- state()
      rows[nrow(rows) + 1L, ] <- ""
      state(rows)
    })
    observeEvent(input$remove, {
      i <- suppressWarnings(as.integer(input$remove_index))
      rows <- state()
      if (length(i) != 1L || is.na(i) || i < 1L || i > nrow(rows)) return()
      state(rows[-i, , drop = FALSE])
    })
    list(rows = reactive(state()), set = function(rows) state(character_frame(rows)))
  })
}

analysis_upload_ui <- function(id, include_shared = TRUE) {
  ns <- NS(id)
  file_controls <- tagList(fileInput(ns("file"), "CSV or Excel workbook", accept = c(".csv", ".xlsx")),
                          uiOutput(ns("sheet_input")))
  tagList(
    if (include_shared) radioButtons(ns("source"), "Data source",
                 c("Upload a file" = "upload", "Use current dataset" = "shared"), inline = TRUE),
    if (include_shared) conditionalPanel("input.source === 'upload'", ns = ns, file_controls) else file_controls,
    uiOutput(ns("input_columns")),
    uiOutput(ns("message"))
  )
}

analysis_suggest_columns <- function(rows, fields, optional, guess_demand = TRUE) {
  aliases <- list(period = c("period", "periodname", "month", "week", "year", "date", "time"),
                  demand = c("demand", "demandforecast", "forecastdemand", "forecast"),
                  days = c("days", "workingdays", "workdays", "daysperperiod"),
                  units = c("units", "unitsproduced", "production"),
                  workers = c("workers", "workforce", "numberofworkers"))
  headers <- gsub("[^a-z0-9]", "", tolower(names(rows)))
  picked <- vapply(fields, function(key) {
    matches <- names(rows)[headers %in% aliases[[key]]]
    if (length(matches) == 1L) return(matches)
    if (!length(matches) && key %in% optional) return("")
    NA_character_
  }, character(1))
  taken <- picked[!is.na(picked) & nzchar(picked)]
  unresolved <- setdiff(which(is.na(picked)), which(fields %in% optional))
  if (guess_demand && length(unresolved) == 1L && fields[unresolved] == "demand" && length(setdiff(names(rows), taken)) == 1L) {
    column <- setdiff(names(rows), taken)
    if (is.numeric(rows[[column]])) picked[unresolved] <- column
  }
  setNames(picked, fields)
}

analysis_mapped_rows <- function(rows, columns) {
  mapped <- lapply(columns, function(name) {
    if (!nzchar(name)) return(as.character(seq_len(nrow(rows))))
    column <- rows[[name]]
    analysis_require(!is.list(column), paste("The column has mixed cell types:", name))
    as.character(column)
  })
  as.data.frame(mapped, stringsAsFactors = FALSE)
}

analysis_upload_server <- function(id, shared, fields, optional, on_import) {
  moduleServer(id, function(input, output, session) {
    message <- reactiveVal(NULL)
    workbook <- reactiveVal(NULL)
    file_data <- reactiveVal(NULL)
    output$message <- renderUI(message())
    handle <- function(operation) tryCatch({
      message(NULL)
      operation()
    }, ppc_data_error = function(e) message(notice(conditionMessage(e), "error")))
    observeEvent(input$file, handle(function() {
      workbook(NULL)
      file_data(NULL)
      file <- input$file
      type <- upload_type(file)
      if (type == "csv") file_data(read_dataset(file$datapath, "csv")) else {
        workbook(list(file = file, sheets = excel_sheets(file$datapath)))
      }
    }))
    output$sheet_input <- renderUI({
      current <- workbook()
      if (is.null(current)) return(NULL)
      tagList(selectInput(session$ns("sheet"), "Worksheet", current$sheets, selectize = FALSE),
              actionButton(session$ns("read_sheet"), "Read Worksheet"))
    })
    observeEvent(input$read_sheet, handle(function() {
      current <- req(workbook())
      sheet <- req(input$sheet)
      file_data(read_dataset(current$file$datapath, "xlsx", sheet))
      message(notice(paste("Worksheet read:", sheet), "success"))
    }))
    current <- reactive({
      if (identical(input$source, "shared")) shared()$dataset$rows else file_data()
    })
    output$input_columns <- renderUI({
      rows <- current()
      if (is.null(rows)) {
        if (identical(input$source, "shared")) return(empty_dataset())
        return(NULL)
      }
      suggested <- analysis_suggest_columns(rows, names(fields), optional)
      selectors <- lapply(names(fields), function(key) {
        choices <- c(if (key %in% optional) c("Use row order" = "") else c("Select a column" = ""), names(rows))
        value <- suggested[[key]]
        selectInput(session$ns(key), fields[[key]], choices,
                    selected = if (is.na(value)) "" else value, selectize = FALSE)
      })
      tagList(
        if (anyNA(suggested)) selectors else tags$details(tags$summary("Change Input Columns"), selectors),
        actionButton(session$ns("import_rows"), "Use This Data", class = "btn-primary")
      )
    })
    observeEvent(input$import_rows, handle(function() {
      rows <- req(current())
      selected <- vapply(names(fields), function(key) {
        value <- input[[key]]
        analysis_require(length(value) == 1L && (key %in% optional || nzchar(value)),
                         paste("Choose the", tolower(fields[[key]]), "to use."))
        value
      }, character(1))
      nonblank <- selected[nzchar(selected)]
      analysis_require(all(nonblank %in% names(rows)) && !anyDuplicated(nonblank),
                       "Select a different column for each field.")
      on_import(analysis_mapped_rows(rows, selected))
      message(notice("Data loaded into the input table below.", "success"))
    }))
  })
}

analysis_csv <- function(filename, result) {
  downloadHandler(filename = function() filename, content = function(file) {
    rows <- req(result())
    write.csv(rows, file, row.names = FALSE, na = "", fileEncoding = "UTF-8")
  })
}

analysis_field <- function(label, type = "csv", value = "", min = NA_real_, choices = NULL) {
  list(label = label, type = type, value = value, min = min, choices = choices)
}

analysis_calculator_ui <- function(id, fields, help, extras = NULL, live = FALSE) {
  ns <- NS(id)
  input_field <- function(name) {
    field <- fields[[name]]
    switch(field$type,
      csv = textAreaInput(ns(name), field$label, field$value, width = "100%", rows = 5),
      text = textInput(ns(name), field$label, field$value, width = "100%"),
      number = numericInput(ns(name), field$label, field$value, min = field$min),
      choice = selectInput(ns(name), field$label, field$choices, selected = field$value, selectize = FALSE))
  }
  setting <- names(fields)[vapply(fields, function(field) field$type %in% c("number", "choice"), logical(1))]
  tagList(
    section_card("Data Input", p(help), div(class = "work-actions", actionButton(ns("example"), "Load Example")),
                 uiOutput(ns("input_message")), extras, lapply(setdiff(names(fields), setting), input_field)),
    if (length(setting)) section_card("Parameter Configuration", div(class = "analysis-grid", lapply(setting, input_field))),
    section_card(NULL, if (!live) actionButton(ns("run"), "Run Analysis", class = "btn-primary"), uiOutput(ns("message"))),
    uiOutput(ns("results"))
  )
}

analysis_calculator_result_ui <- function(ns, result) {
  selection <- function(id, label, choices) selectInput(ns(id), label, names(choices), selectize = FALSE)
  tagList(
    section_card("Results", p(result$message),
      if (!is.null(result$warning) && result$warning != result$message) notice(result$warning),
      selection("table_name", "Results table", result$tables), DT::DTOutput(ns("table"), fill = FALSE),
      if (length(result$plots)) tagList(selection("plot_name", "Visualization", result$plots), plotOutput(ns("plot"), height = 360))),
    if (length(result$snapshots)) section_card("Step-by-Step Calculations",
      selection("step_name", "Calculation step", result$snapshots), DT::DTOutput(ns("step"), fill = FALSE)),
    section_card("Output Actions", downloadButton(ns("download"), "Download Selected Results Table"),
                 if (length(result$snapshots)) downloadButton(ns("download_step"), "Download Selected Step"))
  )
}

analysis_calculator_choice <- function(items, option) {
  req(length(items) > 0L)
  if (isTruthy(option) && option %in% names(items)) items[[option]] else items[[1L]]
}

analysis_png <- function(filename, draw) {
  downloadHandler(filename = function() filename, content = function(file) {
    grDevices::png(file, width = 1100, height = 650, res = 120)
    on.exit(grDevices::dev.off(), add = TRUE)
    draw()
  })
}
