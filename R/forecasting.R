forecasting_ui <- function(id, entry) {
  analysis_panels(id, entry, list())
}

forecasting_workspace_ui <- function(id) {
  ns <- NS(id)
  div(
    "data-analysis-workspace" = id,
    section_card(
      "Historical Demand",
      tags$details(tags$summary("Import Demand Data"), analysis_upload_ui(ns("upload"))),
      div(class = "work-actions",
          selectInput(ns("example_name"), "Sample dataset", forecast_sample_choices(), selected = "steady", selectize = FALSE),
          actionButton(ns("example"), "Load Sample")),
      uiOutput(ns("example_note")),
      analysis_editor_ui(ns("editor"), "Double-click cells to edit period labels or observations. Use ascending ISO dates, ordered period numbers, or labels in time order.")
    ),
    uiOutput(ns("guidance")),
    section_card(
      "Forecast Configuration",
      div(class = "analysis-grid",
          selectInput(ns("selection"), "Forecast methods", c("Choose one method" = "Manual", "Compare methods" = "Automatic comparison"), selectize = FALSE),
          conditionalPanel("input.selection === 'Manual'", ns = ns,
                           selectInput(ns("method"), "Forecasting method", forecast_method_choices(), selectize = FALSE)),
          selectInput(ns("parameter_mode"), "Parameter selection", c("Manual", "Automatic optimization"), selectize = FALSE),
          conditionalPanel("input.parameter_mode === 'Automatic optimization' || input.selection === 'Automatic comparison'", ns = ns,
                           selectInput(ns("metric"), "Error measure to minimize", c("MAD", "MSE", "MAPE"), selectize = FALSE)),
          numericInput(ns("horizon"), "Forecast horizon", 4, 1, 104, 1),
          conditionalPanel("input.selection === 'Automatic comparison' || ['quick_seasonal','decomposition','winters'].includes(input.method)", ns = ns,
                           numericInput(ns("season"), "Periods per season", 4, 2, 52, 1))),
      conditionalPanel("input.selection === 'Automatic comparison'", ns = ns,
                       selectInput(ns("methods"), "Methods to compare", forecast_method_choices(),
                                   selected = names(forecast_names), multiple = TRUE)),
      tags$details(open = NA, tags$summary("Method parameters and diagnostics"),
                   forecast_parameter_ui(ns)),
      actionButton(ns("run"), "Run Forecast", class = "btn-primary"),
      uiOutput(ns("state"))
    ),
    uiOutput(ns("result"))
  )
}

forecast_parameter_ui <- function(ns) {
  numeric <- function(key, label, value, min, max, step = 1) numericInput(ns(key), label, value, min, max, step)
  mode <- function(value, ...) conditionalPanel(paste0("input.parameter_mode === '", value, "'"), ns = ns, ...)
  show <- function(methods, ...) {
    allowed <- paste0("[", paste(sprintf("'%s'", methods), collapse = ","), "]")
    condition <- paste0("input.selection === 'Automatic comparison' ? (input.methods || []).some(function(method) { return ",
                        allowed, ".includes(method); }) : ", allowed, ".includes(input.method)")
    conditionalPanel(condition, ns = ns, div(class = "analysis-grid", ...))
  }
  tagList(
    show(c("moving_average", "weighted_average"),
         mode("Manual", numeric("window", "Moving average window", 3, 1, 52)),
         mode("Automatic optimization", numeric("max_window", "Maximum searched window", 8, 1, 24))),
    show("weighted_average", mode("Manual", textInput(ns("weights"), "Weights, newest to oldest", "0.5,0.3,0.2"))),
    show(c("decomposition", "winters"), selectInput(ns("variant"), "Seasonal model", c("Multiplicative", "Additive"))),
    show("decomposition", checkboxInput(ns("pad_edges"), "Estimate endpoint CMAs using the Nahmias method", FALSE)),
    show(forecast_smooth,
         mode("Manual", numeric("alpha", "Alpha", .2, 0, 1, .01)),
         selectInput(ns("initialization"), "Initialization", c("Regression", "Manual")),
         conditionalPanel("input.initialization === 'Manual'", ns = ns, numericInput(ns("level"), "Initial level", 100))),
    show(c("simple_smoothing", "holt"), conditionalPanel("input.initialization === 'Regression'", ns = ns,
         numeric("baseline", "Regression baseline periods", 4, 2, 104))),
    show(c("holt", "winters"), mode("Manual", numeric("beta", "Beta", .1, 0, 1, .01)),
         conditionalPanel("input.initialization === 'Manual'", ns = ns, numericInput(ns("slope"), "Initial slope", 0))),
    show("winters", mode("Manual", numeric("gamma", "Gamma", .1, 0, 1, .01)),
         conditionalPanel("input.initialization === 'Manual'", ns = ns,
                          textInput(ns("factors"), "Initial seasonal factors in period order", "1,1,1,1"))),
    show(c("ar", "arma", "arima"), mode("Manual", numeric("p", "AR order (p)", 1, 0, 8)),
         mode("Automatic optimization", numeric("max_p", "Maximum searched p", 2, 1, 5))),
    show("arima", checkboxInput(ns("auto_difference"), "Suggest differencing order from initial lag and trend", TRUE),
         conditionalPanel("!input.auto_difference", ns = ns, numeric("d", "Differencing order (d)", 0, 0, 2)),
         conditionalPanel("input.auto_difference", ns = ns, numeric("max_d", "Maximum suggested d", 2, 0, 2))),
    show(c("ma", "arma", "arima"), mode("Manual", numeric("q", "MA order (q)", 1, 0, 8)),
         mode("Automatic optimization", numeric("max_q", "Maximum searched q", 2, 1, 5))),
    show(forecast_box, numeric("lag", "Maximum ACF and PACF lag", 16, 1, 60))
  )
}

forecast_read_parameters <- function(input, method, comparing) {
  p <- forecast_defaults()
  for (key in c("alpha", "beta", "gamma", "level", "slope", "variant", "initialization", "pad_edges", "auto_difference", "metric",
                "baseline", "window", "max_window")) {
    if (!is.null(input[[key]])) p[[key]] <- input[[key]]
  }
  number <- function(key, min, max) analysis_integer(input[[key]], min, max, key)
  p$season <- number("season", 2, 52)
  p$lag <- number("lag", 1, 60)
  raw <- function(key) if (is.null(input[[key]])) NA_real_ else input[[key]]
  p$order <- c(raw("p"), raw("d"), raw("q"))
  p$max_order <- c(raw("max_p"), number("max_d", 0, 2), raw("max_q"))
  values <- function(key, label) {
    result <- analysis_attempt(function() list(values = analysis_number_list(input[[key]], label)))
    if (is.null(result$error)) result$values else numeric()
  }
  if (method == "weighted_average" && input$parameter_mode == "Manual" || comparing && input$parameter_mode == "Manual") {
    p$weights <- values("weights", "weights")
  }
  if (p$initialization == "Manual" && (method == "winters" || comparing)) p$factors <- values("factors", "seasonal factors")
  p
}

forecast_plot <- function(result) {
  y <- result$series$y
  n <- length(y)
  future <- result$future
  all_values <- unlist(future[names(future) != "Period"])
  plot(seq_len(n), y, type = "l", lwd = 2, xlim = c(1, n + nrow(future)),
       ylim = range(c(y, result$fit$fitted, all_values), finite = TRUE), xlab = "Sequential period", ylab = "Demand")
  index <- n + seq_len(nrow(future))
  if ("Lower_95" %in% names(future)) {
    lines(index, future$Lower_95, col = "grey55", lty = 3)
    lines(index, future$Upper_95, col = "grey55", lty = 3)
    lines(index, future$Lower_80, col = "grey45", lty = 4)
    lines(index, future$Upper_80, col = "grey45", lty = 4)
  }
  lines(seq_len(n), result$fit$fitted, col = "grey45", lty = 2)
  lines(c(n, index), c(tail(y, 1L), future$Forecast), type = "o", pch = 16, lwd = 2)
  abline(v = n, lty = 3, col = "grey55")
  legend("topleft", c("Observed", "Historical fit", "Future forecast"), lty = c(1, 2, 1),
         pch = c(NA, NA, 16), col = c("black", "grey45", "black"), bty = "n")
}

forecast_correlation_plot <- function(result) {
  vectors <- list(Original = result$series$y)
  d <- result$calibration$p$order[2L]
  if (result$method %in% forecast_box) {
    vectors[["Differenced"]] <- if (d > 0) diff(result$series$y, differences = d) else result$series$y
    vectors[["Residual"]] <- result$fit$residual
  }
  previous <- par(mfrow = c(length(vectors), 2), mar = c(3, 4, 2, 1))
  on.exit(par(previous))
  for (name in names(vectors)) {
    table <- forecast_correlogram(vectors[[name]], result$calibration$p$lag)
    for (kind in c("ACF", "PACF")) {
      if (!nrow(table)) {
        plot.new()
        title(paste(name, kind, "unavailable"))
        next
      }
      plot(table$Lag, table[[kind]], type = "h", lwd = 2, ylim = range(table[[kind]], table$Lower, table$Upper),
           xlab = "Lag", ylab = kind, main = paste(name, kind))
      abline(h = 0)
      abline(h = c(table$Lower[1], table$Upper[1]), lty = 2, col = "grey45")
      flagged <- table[[paste0(kind, "_flag")]]
      points(table$Lag[flagged], table[[kind]][flagged], pch = 16)
    }
  }
}

forecasting_server <- function(id, data, entry, flow) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    analysis_method_navigation(input, session, entry, flow)
    editor <- analysis_editor_server("editor", data.frame(period = 1:3, demand = rep("", 3L)))
    analysis_upload_server("upload", data, c(period = "Period or time column", demand = "Demand column"), "period", editor$set)
    guidance <- reactive({
      rows <- editor$rows()
      req(any(!is.na(rows$demand) & nzchar(trimws(rows$demand))))
      analysis_attempt(function() forecast_first_look(rows))
    })
    output$guidance <- renderUI({
      value <- guidance()
      next_step <- if (is.null(value$error)) actionButton(ns("apply_guidance"), "Use Suggested Method")
      section_card("Forecast Suggestion", forecast_first_look_ui(value, next_step))
    })
    observeEvent(input$apply_guidance, {
      method <- req(guidance()$method)
      updateSelectInput(session, "selection", selected = "Manual")
      updateSelectInput(session, "method", selected = method)
      flow$open_page(paste0(id, "__", method))
    })
    example_note <- reactiveVal(NULL)
    output$example_note <- renderUI(example_note())
    observeEvent(input$example, {
      key <- req(input$example_name)
      example <- req(forecast_sample(key))
      period <- if (is.null(example$period)) seq_along(example$y) else example$period
      editor$set(data.frame(period = period, demand = example$y))
      for (field in intersect(names(example), c("window", "horizon", "alpha", "beta", "gamma", "level", "slope", "season", "p", "d", "q"))) {
        updateNumericInput(session, field, value = example[[field]])
      }
      if (!is.null(example$weights)) updateTextInput(session, "weights", value = example$weights)
      if (!is.null(example$factors)) updateTextInput(session, "factors", value = example$factors)
      updateSelectInput(session, "initialization", selected = if (is.null(example$initialization)) "Regression" else example$initialization)
      updateSelectInput(session, "variant", selected = "Multiplicative")
      updateCheckboxInput(session, "pad_edges", value = isTRUE(example$pad_edges))
      if (!is.null(example$d)) updateCheckboxInput(session, "auto_difference", value = FALSE)
      if (key %in% names(forecast_names)) {
        updateSelectInput(session, "selection", selected = "Manual")
        updateSelectInput(session, "method", selected = key)
        updateSelectInput(session, "parameter_mode", selected = "Manual")
      }
      choices <- unlist(forecast_sample_choices(), use.names = FALSE)
      labels <- unlist(lapply(forecast_sample_choices(), names), use.names = FALSE)
      example_note(notice(paste(labels[match(key, choices)], "loaded into Historical Demand."), "success"))
    })
    snapshot <- reactive({
      keys <- c("selection","method","methods","parameter_mode","metric","horizon","season","window","max_window",
        "weights","variant","pad_edges","alpha","beta","gamma","initialization","baseline","level","slope","factors",
        "p","d","q","max_p","max_d","max_q","auto_difference","lag")
      list(rows = editor$rows(), settings = setNames(lapply(keys, function(key) input[[key]]), keys))
    })
    evaluated <- eventReactive(input$run, {
      settings <- snapshot()
      computed <- analysis_attempt(function() withProgress(message = "Evaluating forecasting models", value = .25, {
        series <- forecast_input(settings$rows)
        y <- series$y
        h <- analysis_integer(input$horizon, 1, 104, "Forecast horizon")
        automatic <- identical(input$parameter_mode, "Automatic optimization")
        comparing <- identical(input$selection, "Automatic comparison")
        method <- req(input$method)
        p <- forecast_read_parameters(input, method, comparing)
        comparison <- NULL
        if (comparing) {
          methods <- intersect(names(forecast_names), input$methods)
          analysis_require(length(methods) > 0L, "Select at least one model to evaluate.")
          comparison <- forecast_compare(y, h, methods, p, automatic)
          method <- comparison$winner
          if (is.na(method)) return(list(comparison = comparison, series = series))
          calibration <- comparison$candidates[[method]]$calibration
        } else calibration <- forecast_calibrate(y, method, p, automatic)
        fit <- forecast_fit(y, h, method, calibration$p)
        steps <- data.frame(Period = series$period, Actual = y, Forecast = fit$fitted, Error = fit$fitted - y)
        if (!is.null(fit$steps)) steps <- cbind(steps, fit$steps)
        future <- data.frame(Period = forecast_periods(series, h), Forecast = fit$future)
        standard_error <- fit[["se"]]
        if (!is.null(standard_error)) for (coverage in c(80, 95)) {
          margin <- qnorm((1+coverage/100)/2)*standard_error
          future[[paste0("Lower_", coverage)]] <- future$Forecast - margin
          future[[paste0("Upper_", coverage)]] <- future$Forecast + margin
        }
        interpretation <- if (comparing) sprintf("%s had the lowest chronological %s (%.4g) on the shared evaluation windows with %s.",
                                                   forecast_names[[method]], p$metric, comparison$table[[p$metric]][1L],
                                                   if (automatic) "automatic calibration" else "the configured parameters") else
          paste(forecast_names[[method]], "produced", h, "forecast period(s). Historical errors summarize observed periods.")
        list(method = method, fit = fit, calibration = calibration, series = series, comparison = comparison,
             steps = steps, future = future, interpretation = interpretation,
             accuracy = as.data.frame(as.list(forecast_metrics(y, fit$fitted))))
      }))
      list(input = settings, result = computed)
    })
    current <- reactive({
      req(input$run)
      run <- evaluated()
      req(identical(run$input, snapshot()))
      run$result
    })
    output$state <- renderUI({
      if (!isTruthy(input$run)) return(NULL)
      run <- evaluated()
      if (!identical(run$input, snapshot())) return(notice("Inputs changed. Run the forecast again to update the results."))
      if (!is.null(run$result$error)) return(notice(run$result$error, "error"))
    })
    observeEvent(input$send, {
      result <- req(current())
      forecast <- req(result$future)
      flow$transfer(list(rows = forecast[c("Period", "Forecast")], method = forecast_names[[result$method]], horizon = nrow(forecast)))
      showNotification("Forecast sent. Open Aggregate Planning to import it into the input table.", type = "message")
    })

    output$result <- renderUI({
      result <- current()
      if (!is.null(result$error)) return(NULL)
      table <- function(name) DT::DTOutput(ns(name), fill = FALSE)
      tagList(
        if (!is.null(result$comparison)) section_card("Chronological Model Comparison", table("comparison"),
          plotOutput(ns("comparison_plot"), height = 300), plotOutput(ns("validation_plot"), height = 300),
          div(class = "work-actions", downloadButton(ns("download_comparison"), "Download Comparison"),
              downloadButton(ns("download_comparison_chart"), "Download Error Chart"))),
        if (is.null(result$method)) notice("No eligible model returned a usable validation score.", "error") else tagList(
          section_card("Forecast Results", p(result$interpretation),
                       plotOutput(ns("forecast_plot"), height = 340), table("future"),
                       div(class = "work-actions", downloadButton(ns("download_forecast"), "Download Forecast"),
                           downloadButton(ns("download_chart"), "Download Chart"),
                           actionButton(ns("send"), "Send Forecast to Aggregate Planning", class = "btn-primary")),
                       p("The displayed model, forecast periods and values are sent as a copy. Aggregate Planning imports it only when requested.")),
          section_card("Historical Accuracy", table("accuracy"), downloadButton(ns("download_accuracy"), "Download Accuracy"),
                       p("MAPE excludes zero actuals. A blank historical score means no earlier training window was available. Future observations have no realized error.")),
          section_card("Calculation Details",
                       p(forecast_parameter_text(result$method, result$calibration$p)),
                       p(sprintf("%s. Criterion: %s. Score: %s", result$calibration$status, result$calibration$criterion,
                                 if (is.finite(result$calibration$score)) signif(result$calibration$score, 6) else "not applicable")),
                       p(switch(result$method, moving_average = "The latest window mean is used for every future step.",
                                weighted_average = "Each future estimate is fed back into the weighted window for the next step.",
                                quick_seasonal = "Seasonal factors multiply the grand mean.",
                                decomposition = "Regress the deseasonalized series on time, then apply the forecast period's seasonal index.",
                                "")),
                       table("steps"), downloadButton(ns("download_steps"), "Download Calculations"),
                       if (!is.null(result$fit$initial)) table("initial"),
                       if (!is.null(result$fit$seasonal)) table("seasonal"),
                       if (!is.null(result$fit$steps) && any(names(result$fit$steps) %in% c("Trend", "Deseasonalized"))) plotOutput(ns("components"), height = 390)),
          if (result$method %in% forecast_box) section_card("Box–Jenkins Diagnostics",
                       if (!is.null(result$fit$equation)) tagList(p(result$fit$equation), p(result$fit$series_definition),
                         p("AR terms multiply past values of z. MA terms multiply past innovations e. The fitted R equation adds each MA estimate times its innovation. The course equation subtracts each b times its innovation, so the table gives b = −R estimate."),
                         table("coefficients"), table("diagnostics"),
                         p("Review the residual Ljung–Box p-value together with its correlogram."),
                         plotOutput(ns("series_diagnostics"), height = 420)),
                       plotOutput(ns("correlations"), height = 640), table("lags"),
                       div(class = "work-actions", downloadButton(ns("download_lags"), "Download ACF and PACF"),
                           downloadButton(ns("download_correlogram"), "Download Correlograms")))
        )
      )
    })
    outputs <- list(
      future = reactive(current()$future), accuracy = reactive(current()$accuracy),
      steps = reactive(current()$steps), initial = reactive(current()$fit$initial),
      seasonal = reactive(current()$fit$seasonal),
      coefficients = reactive(current()$fit$coefficients), comparison = reactive({
        rows <- req(current()$comparison$table)
        rows[setdiff(names(rows), "ID")]
      }),
      diagnostics = reactive(as.data.frame(as.list(current()$fit$diagnostics))),
      lags = reactive({
        result <- current()
        lag <- result$calibration$p$lag
        series <- list(Original = result$series$y)
        d <- result$calibration$p$order[2L]
        if (!is.null(result$fit$residual)) {
          series$Differenced <- if (d > 0L) diff(series$Original, differences = d) else series$Original
          series$Residual <- result$fit$residual
        }
        do.call(rbind, lapply(names(series), function(name) {
          table <- forecast_correlogram(series[[name]], lag)
          if (nrow(table)) cbind(Series = name, table) else NULL
        }))
      })
    )
    for (key in names(outputs)) local({
      name <- key
      output[[name]] <- DT::renderDT(analysis_table(req(outputs[[name]]())), server = FALSE)
    })
    output$forecast_plot <- renderPlot(forecast_plot(current()))
    output$correlations <- renderPlot(forecast_correlation_plot(current()))
    output$components <- renderPlot({
      steps <- current()$fit$steps
      fields <- intersect(c("Level", "Trend", "Seasonal", "Deseasonalized"), names(steps))
      par(mfrow = c(ceiling(length(fields)/2), 2), mar = c(3,4,2,1))
      for (field in fields) plot(steps[[field]], type = "l", xlab = "Period", ylab = field, main = field)
    })
    output$series_diagnostics <- renderPlot({
      result <- current()
      d <- result$calibration$p$order[2L]
      par(mfrow = c(2,2), mar = c(4,4,2,1))
      plot(result$series$y, type = "l", xlab = "Period", ylab = "Demand", main = "Original")
      plot(if (d > 0L) diff(result$series$y, differences = d) else result$series$y, type = "l",
           xlab = "Period", ylab = "Transformed demand", main = paste("Differenced series, d =", d))
      plot(result$fit$residual, type = "l", xlab = "Period", ylab = "Innovation", main = "Residual series")
      hist(result$fit$residual, xlab = "Innovation", main = "Residual distribution", col = "grey80")
    })
    comparison_plot <- function() {
      result <- current()
      table <- result$comparison$table
      metric <- isolate(input$metric)
      table <- table[is.finite(table[[metric]]), ]
      validate(need(nrow(table), "No comparison scores are available."))
      par(mar = c(4, 12, 2, 1))
      barplot(rev(table[[metric]]), names.arg = rev(table$Method), horiz = TRUE, las = 1, col = "grey35", xlab = metric)
    }
    output$comparison_plot <- renderPlot(comparison_plot())
    output$validation_plot <- renderPlot({
      candidates <- current()$comparison$candidates
      good <- Filter(function(candidate) !is.null(candidate$predictions), candidates)
      validate(need(length(good), "No forecasts are available for comparison."))
      observed <- good[[1]]$predictions
      observed <- observed[observed$Origin == min(observed$Origin), ]
      all_y <- unlist(lapply(good, function(candidate) candidate$predictions$Forecast))
      plot(observed$Period_index, observed$Actual, ylim = range(c(observed$Actual, all_y)), type = "o", lwd = 3,
           xlab = "Period", ylab = "Demand", main = "First validation origin")
      for (i in seq_along(good)) {
        rows <- good[[i]]$predictions
        rows <- rows[rows$Origin == min(rows$Origin), ]
        lines(rows$Period_index, rows$Forecast, type = "o", pch = i, lty = (i-1) %% 6 + 1, col = "grey35")
      }
      legend("topleft", c("Observed", unname(forecast_names[names(good)])), pch = c(16, seq_along(good)), cex = .72, bty = "n")
    })
    for (key in c("forecast", "steps", "accuracy", "comparison", "lags")) local({
      name <- key
      target <- if (name == "forecast") "future" else name
      output[[paste0("download_", name)]] <- analysis_csv(paste0(name, ".csv"), outputs[[target]])
    })
    output$download_chart <- analysis_png("forecast.png", function() forecast_plot(current()))
    output$download_correlogram <- analysis_png("correlograms.png", function() forecast_correlation_plot(current()))
    output$download_comparison_chart <- analysis_png("forecast_comparison.png", comparison_plot)
  })
}
