inventory_templates <- function() c(
  abc = "inventory_abc.csv", eoq = "inventory_eoq.csv", epq = "inventory_epq.csv",
  all_units = "inventory_price_tiers.csv", discount_policy = "inventory_discount_policy.csv",
  newsvendor = "inventory_discrete_demand.csv", newsvendor_policy = "inventory_newsvendor_policy.csv"
)

inventory_upload_ui <- function(id, title) {
  ns <- NS(id)
  tags$details(class = "work-details", tags$summary(title),
    div(class = "work-actions", downloadButton(ns("template"), "Download CSV Template")),
    fileInput(ns("file"), "CSV or XLSX file", accept = c(".csv", ".xlsx")),
    uiOutput(ns("worksheet")), actionButton(ns("apply"), "Apply Uploaded Data"), uiOutput(ns("status")))
}

inventory_upload_server <- function(id, template_key, apply) {
  moduleServer(id, function(input, output, session) {
    file <- reactiveVal(NULL)
    status <- reactiveVal(NULL)
    filename <- inventory_templates()[[template_key]]
    output$template <- downloadHandler(filename = function() filename, content = function(target) {
      copied <- file.copy(file.path("data", "templates", filename), target, overwrite = TRUE)
      if (!copied) stop("The inventory template is unavailable.")
    })
    output$status <- renderUI(status())
    handle <- function(action) tryCatch(action(), ppc_data_error = function(e) status(notice(conditionMessage(e), "error")))
    observeEvent(input$file, {
      file(NULL)
      status(NULL)
      handle(function() {
        upload <- input$file
        type <- upload_type(upload)
        sheets <- if (type == "xlsx") excel_sheets(upload$datapath) else NULL
        file(list(path = upload$datapath, type = type, sheets = sheets))
        status(notice("File received. Select a worksheet if needed, then apply the data."))
      })
    })
    output$worksheet <- renderUI({
      selected <- req(file())
      if (length(selected$sheets)) selectInput(session$ns("sheet"), "Worksheet", selected$sheets, selectize = FALSE)
    })
    observeEvent(input$apply, handle(function() {
      current <- file()
      analysis_require(!is.null(current), "Choose a CSV or XLSX file first.")
      sheet <- if (current$type == "xlsx") req(input$sheet)
      values <- read_dataset(current$path, current$type, sheet)
      apply(values)
      status(notice("Import applied. Review the updated inputs before calculating.", "success"))
    }))
  })
}

inventory_method_title <- function(key) {
  switch(key, abc = "Item Dollar Volumes", all_units = "Quantity-Price Ranges", newsvendor = "Discrete Demand Distribution")
}

inventory_rows_fields <- function(key) {
  switch(key, abc = c("item_code", "annual_demand", "unit_cost"), all_units = c("min_quantity", "unit_cost"),
         newsvendor = c("demand", "probability"))
}

inventory_render_fields <- function(id, key) {
  ns <- NS(id)
  fields <- inventory_fields(key)
  lapply(names(fields), function(name) {
    field <- fields[[name]]
    widget <- if (field$type == "choice")
      selectInput(ns(name), field$label, field$choices, selected = field$value, selectize = FALSE) else
      numericInput(ns(name), field$label, field$value, min = field$min)
    if (name %in% c("holding_cost", "holding_rate")) {
      conditionalPanel(if (name == "holding_cost") "input.holding_mode === 'Direct'" else "input.holding_mode === 'Rate'",
                       ns = ns, widget)
    } else if (name %in% c("mean", "sd")) conditionalPanel("input.distribution === 'Normal'", ns = ns, widget) else widget
  })
}

inventory_method_ui <- function(id, key) {
  ns <- NS(id)
  table <- length(inventory_rows_fields(key)) > 0
  table_card <- if (table) section_card(inventory_method_title(key),
    if (key == "all_units") p("Enter the first quantity at each price. Each tier ends directly before the next tier starts."),
    if (key == "newsvendor") p("Enter a probability from 0 to 1 for each demand value. Probabilities must add up to 1."),
    inventory_upload_ui(ns("table_file"), "Upload a Table or Download a Template"),
    analysis_editor_ui(ns("input_rows"), "Double-click a cell to edit it. Add or remove rows using the controls below."))
  tagList(
    section_card("Data Input", actionButton(ns("example"), "Load Example"), uiOutput(ns("example_note")),
      if (key != "abc") inventory_upload_ui(ns("policy_file"), "Upload Policy Inputs or Download a Template"),
      div(class = "analysis-grid", inventory_render_fields(id, key))),
    if (key == "newsvendor") conditionalPanel("input.distribution === 'Discrete'", ns = ns, table_card) else table_card,
    section_card(NULL, actionButton(ns("run"), "Calculate Policy", class = "btn-primary"), uiOutput(ns("message"))),
    uiOutput(ns("result"))
  )
}

inventory_method_server <- function(id, key) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    schema <- inventory_fields(key)
    fields <- inventory_rows_fields(key)
    use_table <- length(fields) > 0
    editor <- if (use_table) analysis_editor_server("input_rows",
                         setNames(as.data.frame(as.list(rep("", length(fields)))), fields))
    state <- reactiveVal(NULL)
    example_note <- reactiveVal(NULL)
    output$example_note <- renderUI(example_note())
    use_values <- function(values) {
      for (name in names(values)) {
        if (schema[[name]]$type == "choice") updateSelectInput(session, name, selected = values[[name]]) else
          updateNumericInput(session, name, value = values[[name]])
      }
    }
    observeEvent(input$example, {
      sample <- inventory_examples(key, if (isTruthy(input$distribution)) input$distribution else "Discrete")
      use_values(sample$input)
      if (use_table) editor$set(sample$rows)
      state(NULL)
      example_note(notice(inventory_example_note(key), "success"))
    })
    if (use_table) {
      inventory_upload_server("table_file", key, function(rows) {
        validated <- inventory_validate_table(rows, key, fields)
        editor$set(validated)
        state(NULL)
        example_note(NULL)
      })
    }
    if (key != "abc") {
      id <- switch(key, all_units = "discount_policy", newsvendor = "newsvendor_policy", key)
      inventory_upload_server("policy_file", id, function(rows) {
        values <- inventory_config(rows, key)
        inventory_validate_config(key, values)
        use_values(values)
        state(NULL)
        example_note(NULL)
      })
    }
    snapshot <- reactive({
      settings <- setNames(lapply(names(schema), function(name) input[[name]]), names(schema))
      use_rows <- use_table && (key != "newsvendor" || identical(settings$distribution, "Discrete"))
      list(settings = settings, rows = if (use_rows) editor$rows())
    })
    observeEvent(input$run, {
      observed <- snapshot()
      evaluated <- analysis_attempt(function() inventory_result(key, observed$settings, observed$rows))
      state(list(input = observed, result = evaluated))
    })
    output$message <- renderUI({
      current <- state()
      if (is.null(current)) return(NULL)
      if (!identical(snapshot(), current$input)) return(notice("Inputs changed. Calculate the policy again to refresh the results."))
      if (!is.null(current$result$error)) notice(current$result$error, "error")
    })
    result <- reactive({
      current <- req(state())
      req(identical(snapshot(), current$input), is.null(current$result$error))
      current$result
    })
    output$result <- renderUI({
      current <- result()
      tagList(
        section_card("Policy Recommendation", p(current$policy)),
        section_card("Results", selectInput(ns("table_name"), "Results table", names(current$tables), selectize = FALSE),
                     DT::DTOutput(ns("table"), fill = FALSE)),
        section_card("Interactive Plot",
          if (key %in% c("eoq", "epq")) sliderInput(ns("cycles"), "Order cycles to show", min = 1L, max = 6L, value = 3L),
          p("Hover over the plot or tap it to inspect values."),
          plotOutput(ns("chart"), height = 320, hover = hoverOpts(ns("hover"), delay = 100),
                     click = ns("inspect")),
          textOutput(ns("plot_value"))),
        section_card("Calculation Details", p(current$details),
          if (key == "eoq") p("For a receipt that coincides with the order instant, the outstanding count and shelf threshold are measured before that receipt. The results also show shelf stock immediately after the receipt.")),
        section_card("Output Actions", downloadButton(ns("download"), "Download Selected Table (CSV)"))
      )
    })
    selected <- reactive(analysis_calculator_choice(result()$tables, input$table_name))
    output$table <- DT::renderDT({
      rows <- selected()
      widget <- analysis_table(rows)
      decimals <- names(rows)[vapply(rows, function(x) is.numeric(x) &&
                         any(is.finite(x) & x != trunc(x), na.rm = TRUE), logical(1))]
      if (length(decimals)) widget <- DT::formatSignif(widget, decimals, digits = 7)
      widget
    }, server = FALSE)
    output$chart <- renderPlot(inventory_plot(key, result(), if (isTruthy(input$cycles)) input$cycles else 3L))
    selected_point <- reactiveVal(NULL)
    observeEvent(input$inspect, selected_point(input$inspect$x))
    observeEvent(snapshot(), selected_point(NULL))
    output$plot_value <- renderText({
      shown <- result()
      hovered <- input$hover
      x <- if (is.null(hovered)) selected_point() else hovered$x
      if (length(x) == 1L && is.finite(x)) inventory_plot_value(key, shown, x)
    })
    output$download <- analysis_csv(paste0("inventory_", key, "_policy.csv"), selected)
  })
}

inventory_planning_ui <- function(id, entry) {
  keys <- unlist(lapply(entry$submodules, names), use.names = FALSE)
  pages <- setNames(lapply(keys, function(key) {
    if (key == "overview") {
      methods <- entry$submodules[[2L]]
      return(section_card("Inventory Methods", div(class = "method-directory",
        lapply(names(methods), function(method) route_button(paste(id, method, sep = "__"), methods[[method]], "text-route")))))
    }
    inventory_method_ui(NS(id, key), key)
  }), keys)
  analysis_panels(id, entry, pages)
}

inventory_planning_server <- function(id, data, entry) {
  moduleServer(id, function(input, output, session) {
    for (key in setdiff(unlist(lapply(entry$submodules, names), use.names = FALSE), "overview")) {
      inventory_method_server(key, key)
    }
  })
}
