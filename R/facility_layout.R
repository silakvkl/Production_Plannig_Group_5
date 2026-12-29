facility_layout_ui <- function(id, entry) {
  keys <- unlist(lapply(entry$submodules, names), use.names = FALSE)
  pages <- setNames(lapply(keys, function(key) {
    if (key == "overview") {
      return(section_card("Methods", div(class = "method-directory", lapply(names(entry$submodules), function(group) {
        routes <- entry$submodules[[group]]
        routes <- routes[names(routes) != "overview"]
        if (!length(routes)) return(NULL)
        div(h3(group), tags$ul(lapply(names(routes), function(route) {
          tags$li(route_button(paste(id, route, sep = "__"), routes[[route]], "text-route"))
        })))
      }))))
    }
    informational <- layout_information(key)
    if (!is.null(informational)) return(informational)
    layout_tool_ui(NS(id, key), key)
  }), keys)
  analysis_panels(id, entry, pages)
}

layout_information <- function(key) {
  content <- switch(key,
    patterns = data.frame(
      Pattern = c("Straight", "U-shaped", "L-shaped", "Circular", "Serpentine", "Single row", "Double row", "Multiple rows", "Loop", "Open field"),
      Use = c("Follow a direct sequence, such as receiving through packaging.",
              "Bring the beginning and end near one aisle for a compact work cell.",
              "Turn a sequential route around a corner or building obstruction.",
              "Route work around central equipment or a shared station.",
              "Fit a long route into a compact area with repeated turns.",
              "Align operations for a process that uses one aisle.",
              "Place stations on both sides of a shared aisle, such as parallel work benches.",
              "Use several rows when a larger department group needs parallel aisles.",
              "Circulate material on a closed path, such as a conveyor loop.",
              "Place departments freely and check individual routes and distances.")
    ),
    types = data.frame(
      Layout = c("Fixed position", "Product", "Process", "Group technology / cellular"),
      Volume_and_variety = c("Low volume, high variety", "High volume, low variety", "Low volume, high variety",
                             "Moderate volume, related part families"),
      Flexibility = c("Workers and equipment travel to the stationary product.",
                      "A repeatable sequence supports high throughput. Changes to product mix can require line changes.",
                      "Functional departments support different routing and product mixes.",
                      "Cells group machines and parts. Exceptional jobs may travel between cells."),
      Handling = c("Equipment, resources and parts travel to the project site.",
                   "Sequential stations typically shorten routine moves.",
                   "Routes between functional departments can be long.",
                   "In-cell routes shorten common moves for a part family."),
      Example = c("Shipbuilding", "Assembly line", "Machine shop", "Machining cell")
    )
  )
  if (!is.null(content)) {
    return(section_card("Reference", div(class = "table-responsive", tags$table(
      class = "table align-middle",
      tags$thead(tags$tr(lapply(gsub("_", " ", names(content)), tags$th))),
      tags$tbody(lapply(seq_len(nrow(content)), function(i) tags$tr(lapply(content[i, ], tags$td))))
    ))))
  }
  if (key == "computerized") return(tagList(
    section_card("COFAD", p("An improvement method combining CRAFT-style layout changes with material handling system selection. The lecture illustrates flow sensitivity by varying traffic estimates by 10% to 50%.")),
    section_card("PLANET", p("A construction method using a flow-between chart and priority ratings from 1 to 9 to select and place departments.")),
    notice("The lecture supplies these design concepts. A complete procedure is needed to evaluate either method as an algorithm.")
  ))
  NULL
}

layout_tool_ui <- function(id, key) {
  ns <- NS(id)
  fields <- layout_method_fields(key)
  if (is.null(fields)) return(NULL)
  extra <- tagList(
    if (key == "fms") p("An FMS links programmable machines through controlled material handling. A flexible manufacturing cell applies that idea to a smaller group of machines."),
    if (key == "roc") tags$details(class = "work-details", tags$summary("Upload a Machine–Part Matrix"),
        fileInput(ns("file"), "CSV or Excel workbook", accept = c(".csv", ".xlsx")),
        uiOutput(ns("sheet_input")))
  )
  analysis_calculator_ui(id, fields, layout_method_help(key), extra)
}

layout_tool_server <- function(id, key) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    fields <- layout_method_fields(key)
    message <- reactiveVal(NULL)
    state <- reactiveVal(NULL)
    output$input_message <- renderUI(message())
    observeEvent(input$example, {
      values <- layout_examples(key)
      for (name in names(values)) {
        value <- values[[name]]
        switch(fields[[name]]$type, csv = updateTextAreaInput(session, name, value = value),
               text = updateTextInput(session, name, value = value), number = updateNumericInput(session, name, value = value))
      }
      state(NULL)
      message(notice(layout_example_note(key), "success"))
    })
    if (key == "roc") {
      workbook <- reactiveVal(NULL)
      handle_import <- function(operation) tryCatch(operation(), ppc_data_error = function(e) {
        message(notice(conditionMessage(e), "error"))
      })
      import <- function(rows) {
        validated <- layout_matrix(rows, "Machine–part matrix", binary = TRUE)
        updateTextAreaInput(session, "matrix", value = analysis_write_csv_text(analysis_matrix_rows(validated, "machine")))
        state(NULL)
        message(notice("Matrix imported. Inspect or edit it below before running.", "success"))
      }
      observeEvent(input$file, handle_import(function() {
        workbook(NULL)
        message(NULL)
        file <- input$file
        type <- upload_type(file)
        if (type == "csv") import(read_dataset(file$datapath, type)) else
          workbook(list(path = file$datapath, sheets = excel_sheets(file$datapath)))
      }))
      output$sheet_input <- renderUI({
        file <- req(workbook())
        tagList(selectInput(ns("sheet"), "Worksheet", file$sheets, selectize = FALSE),
                actionButton(ns("read_sheet"), "Read Worksheet"))
      })
      observeEvent(input$read_sheet, handle_import(function() {
        file <- req(workbook())
        import(read_dataset(file$path, "xlsx", req(input$sheet)))
      }))
    }
    snapshot <- reactive(setNames(lapply(names(fields), function(key) input[[key]]), names(fields)))
    observeEvent(input$run, {
      current <- snapshot()
      result <- analysis_attempt(function() layout_method_result(key, current))
      state(list(input = current, result = result))
    })
    result <- reactive({
      checked <- req(state())
      req(identical(snapshot(), checked$input))
      req(is.null(checked$result$error))
      checked$result
    })
    output$message <- renderUI({
      checked <- state()
      if (is.null(checked)) return(NULL)
      if (!identical(snapshot(), checked$input)) return(notice("Inputs changed. Run the analysis again to update the results."))
      if (!is.null(checked$result$error)) return(notice(checked$result$error, "error"))
    })
    output$results <- renderUI(analysis_calculator_result_ui(ns, result()))
    selected <- reactive(analysis_calculator_choice(result()$tables, input$table_name))
    step <- reactive(analysis_calculator_choice(result()$snapshots, input$step_name))
    output$table <- DT::renderDT({
      rows <- selected()
      widget <- analysis_table(rows)
      if (key == "from_to" && identical(rows, result()$tables[["Cell costs and totals"]])) {
        costs <- as.matrix(rows[-nrow(rows), -c(1L, ncol(rows)), drop = FALSE])
        largest <- max(costs)
        if (largest > 0) {
          cells <- which(costs == largest, arr.ind = TRUE)
          for (column in unique(cells[, "col"])) {
            row_ids <- cells[cells[, "col"] == column, "row"]
            widget <- DT::formatStyle(widget, column + 1L,
              backgroundColor = DT::styleRow(row_ids, "#d7eee7"),
              fontWeight = DT::styleRow(row_ids, "bold"))
          }
        }
      }
      decimals <- names(rows)[vapply(rows, function(column) {
        is.numeric(column) && any(is.finite(column) & column != trunc(column), na.rm = TRUE)
      }, logical(1))]
      if (length(decimals)) widget <- DT::formatRound(widget, decimals, digits = 4, mark = "")
      if (key %in% c("rel", "block")) {
        rating <- names(rows)[vapply(rows, function(column) is.character(column) && any(column == "X", na.rm = TRUE), logical(1))]
        if (length(rating)) widget <- DT::formatStyle(widget, rating, backgroundColor = DT::styleEqual("X", "#faecee"),
                                                     color = DT::styleEqual("X", "#892c34"), fontWeight = DT::styleEqual("X", "bold"))
      }
      if (key == "routings" && "Backtracking" %in% names(rows)) {
        widget <- DT::formatStyle(widget, "Backtracking", backgroundColor = DT::styleEqual(TRUE, "#faecee"))
      }
      widget
    }, server = FALSE)
    output$step <- DT::renderDT(analysis_table(step()), server = FALSE)
    output$plot <- renderPlot(analysis_calculator_choice(result()$plots, input$plot_name)())
    output$download <- analysis_csv(paste0(key, "_results.csv"), selected)
    output$download_step <- analysis_csv(paste0(key, "_step.csv"), step)
  })
}

facility_layout_server <- function(id, data, entry) {
  moduleServer(id, function(input, output, session) {
    for (key in unlist(lapply(entry$submodules, names), use.names = FALSE)) {
      if (!is.null(layout_method_fields(key))) layout_tool_server(key, key)
    }
  })
}
