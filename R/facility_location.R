facility_location_ui <- function(id, entry) {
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
    if (key == "location_context") {
      return(tagList(
        section_card("Planar Models",
          p("Planar formulations approximate the region as flat and represent facilities as points. The continuous model assumes site availability across the plane, a suitable common distance metric and costs proportional to travel. The simplest distance objectives omit opening and distribution decisions.")),
        section_card("Discrete and Network Models",
          p("Discrete models choose from an available set of sites. Network models measure distance along permitted road, rail, shipping or utility links. Existing links and their travel costs govern the comparison.")),
        section_card("International Location",
          p("Tariffs, exchange rates, taxes, labor availability, local content rules, language and business culture can affect the viability of an international site."))))
    }
    analysis_calculator_ui(NS(id, key), location_fields(key), location_help(key), live = key == "factor_rating")
  }), keys)
  analysis_panels(id, entry, pages)
}

location_tool_server <- function(id, key) {
  moduleServer(id, function(input, output, session) {
    fields <- location_fields(key)
    live <- key == "factor_rating"
    state <- reactiveVal(NULL)
    example <- reactiveVal(FALSE)
    output$input_message <- renderUI(if (example()) notice(location_example_source(key), "success"))
    observeEvent(input$example, {
      values <- location_example(key)
      for (name in names(values)) {
        value <- values[[name]]
        switch(fields[[name]]$type,
          csv = updateTextAreaInput(session, name, value = value),
          text = updateTextInput(session, name, value = value),
          number = updateNumericInput(session, name, value = value),
          choice = updateSelectInput(session, name, selected = value))
      }
      state(NULL)
      example(TRUE)
    })
    inputs <- reactive(setNames(lapply(names(fields), function(name) input[[name]]), names(fields)))
    if (live) {
      observe({
        current <- inputs()
        req(isTruthy(current$ratings))
        state(list(input = current, value = analysis_attempt(function() location_result(key, current))))
      })
    } else {
      observeEvent(input$run, {
        current <- inputs()
        state(list(input = current, value = analysis_attempt(function() location_result(key, current))))
      })
    }
    output$message <- renderUI({
      current <- state()
      if (is.null(current)) return(NULL)
      if (!identical(current$input, inputs())) {
        if (!live) return(notice("Inputs changed. Run the analysis again to update the results."))
        return(NULL)
      }
      if (!is.null(current$value$error)) notice(current$value$error, "error")
    })
    result <- reactive({
      current <- req(state())
      req(identical(current$input, inputs()), is.null(current$value$error))
      current$value
    })
    output$results <- renderUI(analysis_calculator_result_ui(session$ns, result()))
    selected <- reactive(analysis_calculator_choice(result()$tables, input$table_name))
    step <- reactive(analysis_calculator_choice(result()$snapshots, input$step_name))
    output$table <- DT::renderDT(analysis_table(selected()), server = FALSE)
    output$step <- DT::renderDT(analysis_table(step()), server = FALSE)
    output$plot <- renderPlot(analysis_calculator_choice(result()$plots, input$plot_name)())
    output$download <- analysis_csv(paste0(key, "_results.csv"), selected)
    output$download_step <- analysis_csv(paste0(key, "_step.csv"), step)
  })
}

facility_location_server <- function(id, data, entry) {
  moduleServer(id, function(input, output, session) {
    for (key in unlist(lapply(entry$submodules, names), use.names = FALSE)) {
      if (!is.null(location_fields(key))) location_tool_server(key, key)
    }
  })
}
