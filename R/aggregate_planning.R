aggregate_planning_ui <- function(id, entry) {
  analysis_panels(id, entry, list())
}

aggregate_planning_workspace_ui <- function(id) {
  ns <- NS(id)
  workforce_plan <- "input.method !== 'square_root' || input.selection === 'Automatic comparison'"
  div(
    "data-analysis-workspace" = id,
    section_card(
      "Strategy Selection",
      div(class = "analysis-grid",
          selectInput(ns("selection"), "Planning methods", c("Choose one method" = "Manual", "Compare methods" = "Automatic comparison"), selectize = FALSE),
          conditionalPanel("input.selection === 'Manual'", ns = ns,
                           selectInput(ns("method"), "Planning method", aggregate_method_choices(), selectize = FALSE)))
    ),
    conditionalPanel(workforce_plan, ns = ns,
      section_card("Planning Periods",
        tags$details(tags$summary("Import Planning Data"), analysis_upload_ui(ns("upload"))),
        div(class = "work-actions",
            selectInput(ns("example_name"), "Sample dataset", aggregate_sample_choices, selected = "steady", selectize = FALSE),
            actionButton(ns("example"), "Load Sample")),
        uiOutput(ns("example_message")),
        tags$details(tags$summary("Import a forecast from Forecasting"),
          uiOutput(ns("pending_forecast")),
          numericInput(ns("transfer_days"), "Working days per imported period", 20, min = 1),
          actionButton(ns("import_forecast"), "Import Forecast and Replace Input Rows"),
          uiOutput(ns("transfer_message"))),
        analysis_editor_ui(ns("periods"), "Double-click cells to edit period names, demand, and working days. Include one row per planning period."),
        numericInput(ns("horizon"), "Periods to plan (0 uses all rows)", 0, min = 0, max = 36, step = 1)),
      uiOutput(ns("guidance")),
      section_card("Plant and Cost Configuration", aggregate_config_ui(ns)),
      section_card("Productivity",
        radioButtons(ns("k_mode"), "Productivity source", c("Manual","Historical"), inline = TRUE),
        conditionalPanel("input.k_mode === 'Manual'", ns = ns,
                         numericInput(ns("k"), "Units per worker per working day", 1, min = 0)),
        conditionalPanel("input.k_mode === 'Historical'", ns = ns,
                         tags$details(tags$summary("Import historical production"), analysis_upload_ui(ns("history_upload"), FALSE)),
                         analysis_editor_ui(ns("history"), "Double-click a cell to edit historical units, workers, or days."),
                         uiOutput(ns("productivity")))
      )
    ),
    conditionalPanel("input.method === 'square_root' && input.selection === 'Manual'", ns = ns,
      section_card("Square-Root Allocation",
        p("Minimize annual setup cost at a fixed aggregate quantity. The factor for each family is the square root of setup cost times annual demand."),
        numericInput(ns("quantity"), "Aggregate lot (units)", 300, min = 1),
        checkboxInput(ns("whole_quantity"), "Return a whole-unit allocation", TRUE),
        actionButton(ns("use_plan_quantity"), "Use Selected Plan Production as Aggregate Lot"),
        numericInput(ns("allocation_period"), "Plan period to disaggregate", 1, min = 1, step = 1),
        uiOutput(ns("quantity_message")),
        analysis_editor_ui(ns("families"), "Double-click a cell to edit. Leave the maximum blank when there is no upper bound."))
    ),
    section_card(NULL, actionButton(ns("run"), "Run Planning Analysis", class = "btn-primary"), uiOutput(ns("state"))),
    uiOutput(ns("result"))
  )
}

aggregate_config_ui <- function(ns) {
  settings <- aggregate_defaults()
  fields <- c(workforce = "Initial workforce (workers)", opening = "Initial inventory (units)",
              target = "Desired ending inventory (units)", regular_cap = "Regular production limit per period (units)",
              fixed_regular = "Transportation regular capacity per period (units)",
              overtime_cap = "Overtime capacity per period (units)", subcontract_cap = "Subcontract capacity per period (units)",
              hire = "Hiring cost per worker", fire = "Layoff cost per worker", holding = "Holding cost per unit per period",
              regular = "Regular production cost per unit", payroll = "Payroll per worker per working day",
              overtime = "Overtime cost per unit", subcontract = "Subcontract cost per unit", idle = "Idle cost per unit of unused capacity")
  tagList(
    p("All costs use the same currency unit. Set payroll or regular production cost to zero if they represent the same expense."),
    div(class = "analysis-grid",
        lapply(names(fields), function(key) numericInput(ns(key), fields[[key]], settings[[key]], min = 0))),
    div(class = "analysis-grid",
        checkboxInput(ns("allow_overtime"), "Allow overtime"),
        checkboxInput(ns("allow_idle"), "Allow LP idle capacity"),
        checkboxInput(ns("allow_subcontract"), "Allow subcontracting"),
        checkboxInput(ns("minimum_target"), "Treat ending target as a minimum"),
        checkboxInput(ns("integer"), "Optimize LP with whole workers")),
    conditionalPanel("input.method === 'mixed' || input.selection === 'Automatic comparison'", ns = ns,
      textInput(ns("changes"), "Workforce change periods (row numbers, comma separated)", placeholder = "4, 7")),
    conditionalPanel("input.selection === 'Manual' && ['level', 'mixed'].includes(input.method)", ns = ns,
      textInput(ns("levels"), "Optional manual workforce levels per segment", placeholder = "Leave empty to compute levels"))
  )
}

aggregate_plot <- function(table, compact = FALSE) {
  index <- seq_len(nrow(table))
  matplot(index, table[c("Cumulative_production", "Cumulative_net_demand")], type = "o",
          col = c("black","grey45"), pch = c(16,1), lty = c(1,2), lwd = 2, xaxt = "n",
          xlab = "Period", ylab = "Units", main = if (compact) NULL else "Cumulative Production vs. Cumulative Net Demand")
  axis(1,index,table$Period,las = 2, cex.axis = .8)
  legend("topleft", c("Production", "Net demand"),
         col = c("black","grey45"), lty = c(1,2), pch = c(16,1), bty = "n", cex = .8)
}

aggregate_comparison_rows <- function(plan) {
  summarize <- function(item, label) {
    t <- item$table
    data.frame(Variant = label, Average_workforce = mean(t$Workforce), Peak_workforce = max(t$Workforce),
               Hires = sum(t$Hired), Layoffs = sum(t$Fired), Production = sum(t$Production),
               Ending_inventory = tail(t$Ending_inventory, 1), Ending_target_gap = item$end_gap,
               Total_cost = item$cost, Feasible = item$feasible,
               Violations = paste(names(item$checks)[!item$checks], collapse = ", "))
  }
  result <- rbind(summarize(plan, "Original"), summarize(plan$rounded, "Rounded-up"))
  result$Cost_difference <- result$Total_cost - plan$cost
  result
}

aggregate_period_comparison <- function(plan) {
  original <- plan$table
  rounded <- plan$rounded$table
  fields <- c("Workforce", "Hired", "Fired", "Production", "Regular", "Overtime", "Subcontracted",
              "Idle_capacity", "Ending_inventory", grep("_cost$", names(original), value = TRUE))
  result <- original["Period"]
  for (field in fields) {
    result[[paste(field, "original", sep = "_")]] <- original[[field]]
    result[[paste(field, "rounded", sep = "_")]] <- rounded[[field]]
  }
  result$Period_cost_difference <- rounded$Period_cost - original$Period_cost
  result
}

aggregate_planning_server <- function(id, data, entry, flow) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns
    analysis_method_navigation(input, session, entry, flow)
    empty <- data.frame(period = month.abb[1:3], demand = c("","",""), days = 20)
    periods <- analysis_editor_server("periods", empty)
    history <- analysis_editor_server("history", data.frame(period = "Historical period", units = "", workers = "", days = ""))
    families <- analysis_editor_server("families", aggregate_default_families())
    analysis_upload_server("upload", data, c(period = "Period column", demand = "Demand forecast column", days = "Working days column"),
                           "period", periods$set)
    guidance <- reactive({
      rows <- periods$rows()
      req(any(!is.na(rows$demand) & nzchar(trimws(rows$demand))))
      analysis_attempt(function() aggregate_first_look(rows, req(input$horizon)))
    })
    output$guidance <- renderUI({
      value <- guidance()
      next_step <- if (is.null(value$error)) actionButton(ns("apply_guidance"), "Use Suggested Strategy")
      section_card("Planning Suggestion", aggregate_first_look_ui(value, next_step))
    })
    observeEvent(input$apply_guidance, {
      method <- req(guidance()$method)
      updateSelectInput(session, "selection", selected = "Manual")
      updateSelectInput(session, "method", selected = method)
      flow$open_page(paste0(id, "__", method))
    })
    analysis_upload_server("history_upload", data, c(period = "Period column", units = "Units produced column",
                           workers = "Workers column", days = "Working days column"), "period", history$set)
    example_message <- reactiveVal(NULL)
    transfer_message <- reactiveVal(NULL)
    quantity_message <- reactiveVal(NULL)
    last_plan <- reactiveVal(NULL)
    output$example_message <- renderUI(example_message())
    output$transfer_message <- renderUI(transfer_message())
    output$quantity_message <- renderUI(quantity_message())
    output$pending_forecast <- renderUI({
      transfer <- flow$transfer()
      if (is.null(transfer)) return(notice("No forecast has been sent from Forecasting."))
      tagList(p(sprintf("%s sent %s forecast periods. Importing replaces the editable planning rows.", transfer$method, transfer$horizon)),
              tags$ul(lapply(seq_len(min(transfer$horizon, 6)), function(i) tags$li(sprintf("%s: %.5g", transfer$rows$Period[i], transfer$rows$Forecast[i])))))
    })
    observeEvent(input$import_forecast, {
      transfer <- flow$transfer()
      if (is.null(transfer)) return(transfer_message(notice("Run and send a forecast first.", "error")))
      if (nrow(transfer$rows) > 36L) {
        return(transfer_message(notice("Transfer at most 36 periods. Run a shorter forecast and send it again.", "error")))
      }
      previous <- periods$rows()
      days <- previous$days[match(transfer$rows$Period, previous$period)]
      days[is.na(days) | !nzchar(days)] <- input$transfer_days
      periods$set(data.frame(period = transfer$rows$Period, demand = transfer$rows$Forecast, days = days))
      updateNumericInput(session, "horizon", value = 0L)
      transfer_message(notice(paste(transfer$method, "forecast imported. Review the working days in the table."), "success"))
    })
    observeEvent(input$example, {
      example <- aggregate_examples(req(input$example_name))
      periods$set(example$rows)
      if (!is.null(example$historical)) history$set(example$historical)
      for (key in names(example$settings)) {
        value <- example$settings[[key]]
        if (length(value) != 1L) next
        if (is.logical(value)) updateCheckboxInput(session,key,value = value) else
          if (is.character(value)) updateTextInput(session,key,value = value) else updateNumericInput(session,key,value = value)
      }
      updateNumericInput(session, "horizon", value = 0L)
      updateRadioButtons(session, "k_mode", selected = "Manual")
      example_message(notice(example$note, "success"))
    })
    productivity <- reactive(analysis_attempt(function() aggregate_productivity(history$rows())))
    output$productivity <- renderUI({
      value <- productivity()
      if (!is.null(value$error)) return(notice(value$error))
      tagList(p(sprintf("Total units: %.4g. Total worker-days: %.4g. Calculated K: %.5g.",value$units,value$days,value$k)),
              DT::DTOutput(ns("productivity_table"), fill = FALSE), plotOutput(ns("productivity_plot"), height = 220))
    })
    output$productivity_table <- DT::renderDT(analysis_table(req(productivity()$table)), server = FALSE)
    output$productivity_plot <- renderPlot({
      value <- req(productivity()$table)
      barplot(value$K, names.arg = value$Period, ylab = "Units per worker-day", col = "grey35")
    })
    snapshot <- reactive({
      keys <- unique(c("selection","method","horizon","k_mode","quantity","whole_quantity",names(aggregate_defaults())))
      list(input = setNames(lapply(keys, function(key) input[[key]]), keys), periods = periods$rows(),
           history = history$rows(), families = families$rows())
    })
    planning_inputs <- function(state) {
      keep <- setdiff(names(state$input), c("method", "selection", "quantity", "whole_quantity"))
      list(periods = state$periods, history = state$history, input = state$input[keep])
    }
    evaluated <- eventReactive(input$run, {
      settings <- snapshot()
      computed <- analysis_attempt(function() withProgress(message = "Evaluating planning strategies", value = .3, {
        method <- req(input$method)
        automatic <- identical(input$selection,"Automatic comparison")
        if (method == "square_root" && !automatic) {
          return(list(allocation = aggregate_square_root(settings$families,input$quantity,input$whole_quantity)))
        }
        p <- aggregate_defaults()
        scalar_keys <- setdiff(names(p),c("changes","levels"))
        for (key in scalar_keys) p[[key]] <- input[[key]]
        if (identical(input$k_mode,"Historical")) {
          calculated <- productivity()
          if (!is.null(calculated$error)) stop_data(calculated$error)
          p$k <- calculated$k
        }
        p <- aggregate_validate_config(p)
        p$changes <- if ((automatic || method=="mixed") && nzchar(input$changes)) analysis_number_list(input$changes,"change periods") else numeric()
        p$levels <- if (!automatic && method %in% c("mixed","level") && nzchar(input$levels)) analysis_number_list(input$levels,"workforce levels") else numeric()
        limit <- analysis_integer(input$horizon, 0, nrow(settings$periods), "Planning horizon")
        d <- aggregate_data(if (limit > 0L) head(settings$periods,limit) else settings$periods)
        plans <- if (automatic) setNames(lapply(head(names(aggregate_names),-1L),function(key) aggregate_candidate(d,p,key)),
                                         head(names(aggregate_names),-1L)) else setNames(list(aggregate_candidate(d,p,method,TRUE)), method)
        comparison <- aggregate_strategy_comparison(plans)
        transport_comparison <- NULL
        if (automatic || method == "optimal") {
          keys <- c("north_west", "cheapest_cell", "optimal")
          transport <- if (automatic) plans[keys] else
            c(setNames(lapply(keys[1:2], function(key) aggregate_candidate(d, p, key)), keys[1:2]), plans)
          rows <- aggregate_strategy_comparison(transport)$table
          rows <- rows[match(keys, rows$ID), ]
          if (is.null(rows$Transportation_optimality_gap)) rows$Transportation_optimality_gap <- NA_real_
          transport_comparison <- rows[c("Strategy", "Total_cost", "Feasible", "Transportation_optimality_gap", "Status")]
        }
        if (automatic) method <- comparison$winner
        plan <- if (!is.na(method)) plans[[method]] else NULL
        if (!is.null(plan$table)) last_plan(list(table = plan$table, inputs = planning_inputs(settings)))
        list(plan = plan, plans = plans, method = method, comparison = comparison$table,
             transportation = transport_comparison,
             automatic = automatic, k = p$k)
      }))
      list(input = settings,result = computed)
    })
    current <- reactive({
      req(input$run)
      result <- evaluated()
      req(identical(result$input,snapshot()))
      result$result
    })
    observeEvent(input$use_plan_quantity, {
      previous <- last_plan()
      if (is.null(previous) || !identical(previous$inputs, planning_inputs(snapshot()))) {
        return(quantity_message(notice("Run a production plan with the current planning inputs first.", "error")))
      }
      table <- previous$table
      tryCatch({
        i <- analysis_integer(input$allocation_period,1,nrow(table),"Allocation period")
        updateNumericInput(session,"quantity",value = table$Production[i])
        quantity_message(notice(paste("Loaded production for",table$Period[i]),"success"))
      }, ppc_data_error = function(e) quantity_message(notice(conditionMessage(e),"error")))
    })
    output$state <- renderUI({
      if (!isTruthy(input$run)) return(NULL)
      run <- evaluated()
      if (!identical(run$input,snapshot())) return(notice("Inputs changed. Run the analysis again to refresh the plan."))
      if (!is.null(run$result$error)) return(notice(run$result$error,"error"))
    })
    output$result <- renderUI({
      value <- current()
      if (!is.null(value$error)) return(NULL)
      table <- function(id) DT::DTOutput(ns(id), fill = FALSE)
      if (!is.null(value$allocation)) {
        return(section_card("Product Family Allocation",
          p(sprintf("Continuous total: %.6g units. %s",sum(value$allocation$Continuous_quantity),
                    if (all(is.na(value$allocation$Whole_quantity))) "" else paste("Whole-unit total:",sum(value$allocation$Whole_quantity)))),
          table("allocation"),plotOutput(ns("allocation_plot"),height=280),
          downloadButton(ns("download_allocation"),"Download Allocation")))
      }
      plan <- value$plan
      tagList(
        if (value$automatic) section_card("Strategy Comparison",
          p("The recommendation ranks feasible workforce plans on comparable costs. Transportation assumes fixed supply capacities and excludes hiring, layoffs and payroll."),
          table("strategies"), selectInput(ns("review_method"), "Inspect evaluated plan",
            setNames(names(value$plans),aggregate_names[names(value$plans)]),
            selected = if (is.na(value$method)) names(value$plans)[1L] else value$method, selectize=FALSE),
          plotOutput(ns("cost_comparison"),height=260),downloadButton(ns("download_strategies"),"Download Comparison")),
        if (value$automatic) {
          if (is.null(plan)) notice("No comparable workforce plan met all constraints.","error") else
            notice(sprintf("%s has the lowest cost among feasible workforce plans evaluated (%.2f). Peak workforce %.2f, ending inventory %.2f.",
                           aggregate_names[[value$method]],plan$cost,max(plan$table$Workforce),tail(plan$table$Ending_inventory,1L)),"success")
        },
        uiOutput(ns("plan_result"))
      )
    })
    plan <- reactive({
      value <- current()
      method <- if (isTRUE(value$automatic) && isTRUE(input$review_method %in% names(value$plans))) input$review_method else value$method
      if (!length(method) || is.na(method)) return(NULL)
      value$plans[[method]]
    })
    output$plan_result <- renderUI({
      value <- req(plan())
      table <- function(name) DT::DTOutput(ns(name), fill = FALSE)
      tagList(
        if (!is.null(value$error)) notice(value$error,"error"),
        if (!is.null(value$layout)) section_card("Transportation Tableau",
          p("Unavailable cells are blank. The dummy destination represents unused capacity. Opening inventory is fully accounted for. Fixed capacities exclude workforce costs."),
          if (!is.null(current()$transportation)) tags$details(open = NA, tags$summary("Compare Transportation Methods"),
            p("North-West Corner and Cheapest Cell First construct initial allocations. The optimal method minimizes cost over the same allowed routes and capacities. A cost gap is available when both plans are feasible."),
            table("transport_comparison"), downloadButton(ns("download_transport_comparison"), "Download Transportation Comparison")),
          table("supply"),table("destinations"),table("matrix_cost"),table("matrix_allocation"),
          if (!is.null(value$allocation$steps)) table("transport_steps"),
          if (!is.null(value$allocation$unmet)) table("unmet"),
          downloadButton(ns("download_transport"),"Download Allocation Matrix"),
          if (!is.null(value$allocation$steps)) downloadButton(ns("download_transport_steps"),"Download Allocation Steps")),
        if (!is.null(value$table)) tagList(
          section_card("Plan Results",
            p(sprintf("Total cost %.2f. Productivity K %.5g. Ending inventory gap %.4g.",
                      value$cost,current()$k,value$end_gap)),
            if (!is.null(value$solver)) p(sprintf("Solver: %s. Objective %.2f. %s constraints. %s.",
              value$solver$status,value$solver$objective,value$solver$constraints,
              if (value$solver$integer) "Whole workforce optimized" else "Continuous workforce optimized")),
            if (!is.null(value$solver)) tags$details(tags$summary("Linear Programming Model"),
              p("Minimize the sum across periods of payroll × working days × W + hiring cost × H + layoff cost × F + regular unit cost × R + holding cost × I + overtime unit cost × O + subcontract unit cost × S + idle unit cost × U."),
              p("All variables are nonnegative. W is workforce, H is hires, F is layoffs, R is regular output, I is ending inventory, O is overtime, S is subcontracting, and U is idle capacity."),
              p("W = prior W + H − F. R + U = K × working days × W. I = prior I + R + O + S − demand. The first period uses the configured starting workforce and inventory."),
              h4("Objective Coefficients by Period"), table("lp_rates"),
              h4("Solver Decisions by Period"), table("lp_decisions"),
              h4("Constraint Values and Binding Status"), table("lp_bounds")),
            notice(if (value$feasible) "All plan checks passed." else paste("Constraint failures:",paste(names(value$checks)[!value$checks],collapse=", ")),
                   if (value$feasible) "success" else "error"),
            table("plan"),downloadButton(ns("download_plan"),"Download Plan")),
          section_card("Cumulative Production vs. Cumulative Net Demand",
                       p("Net demand subtracts opening inventory and includes the ending target in the final period."),
                       plotOutput(ns("cumulative"),height=350),downloadButton(ns("download_chart"),"Download Chart")),
          section_card("Cost and Operations",table("cost"),plotOutput(ns("operations"), height = "auto")),
          if (!is.null(value$rounded)) section_card("Fractional vs. Whole Workforce",
            p("Workers are rounded up by period or segment. Production, inventory and all applicable costs are recalculated. The rounded plan may violate the ending target."),
            if (!is.null(value$rounded$rounding_note)) notice(value$rounded$rounding_note),
            table("rounded_summary"),plotOutput(ns("rounded_chart"), height = "auto"),
            tags$details(open = NA, tags$summary("Compare Original and Rounded Plans by Period"), table("rounded_periods")),
            tags$details(tags$summary("Rounded plan by period"),table("rounded_plan")),
            div(class = "work-actions", downloadButton(ns("download_rounded"),"Download Rounded Plan"),
                downloadButton(ns("download_rounded_periods"), "Download Period Comparison")))
        )
      )
    })
    matrix_table <- function(matrix) {
      matrix[!is.finite(matrix)] <- NA_real_
      data.frame(Source = rownames(matrix),matrix,check.names=FALSE,row.names=NULL)
    }
    outputs <- list(
      allocation = reactive(current()$allocation), strategies = reactive(current()$comparison),
      plan = reactive(plan()$table), cost = reactive(data.frame(Category=names(plan()$breakdown),Cost=unname(plan()$breakdown))),
      rounded_summary = reactive(aggregate_comparison_rows(req(plan()))), rounded_plan = reactive(plan()$rounded$table),
      rounded_periods = reactive(aggregate_period_comparison(req(plan()))),
      lp_rates = reactive(plan()$solver$rates), lp_decisions = reactive(plan()$solver$decisions), lp_bounds = reactive(plan()$solver$bounds),
      transport_comparison = reactive(current()$transportation),
      supply = reactive(plan()$layout$sources),
      destinations = reactive(data.frame(Destination=names(plan()$layout$demand),Units=unname(plan()$layout$demand))),
      matrix_cost = reactive(matrix_table(req(plan()$layout$costs))),
      matrix_allocation = reactive(matrix_table(req(plan()$allocation$allocation))),
      transport_steps = reactive(plan()$allocation$steps), unmet = reactive(plan()$allocation$unmet)
    )
    for (key in names(outputs)) local({
      name <- key
      output[[name]] <- DT::renderDT({
        rows <- req(outputs[[name]]())
        widget <- analysis_table(rows)
        if (name %in% c("plan", "cost", "rounded_summary", "rounded_plan", "rounded_periods", "lp_decisions", "lp_bounds")) {
          numeric_columns <- names(rows)[vapply(rows, is.numeric, logical(1))]
          widget <- DT::formatRound(widget, numeric_columns, digits = 4, mark = "")
        }
        widget
      }, server = FALSE)
    })
    compact_plot <- function(name) isTRUE(session$clientData[[paste0("output_", ns(name), "_width")]] < 500)
    output$cumulative <- renderPlot(aggregate_plot(req(plan()$table), compact_plot("cumulative")))
    output$operations <- renderPlot({
      t <- req(plan()$table)
      par(mfrow = if (compact_plot("operations")) c(4, 1) else c(2, 2), mar = c(4, 4, 2, 1))
      barplot(t(as.matrix(t[c("Regular","Overtime","Subcontracted")])),names.arg=t$Period,
              col=c("grey20","grey55","grey80"),ylab="Units",main="Production by source",
              legend.text=c("Regular","Overtime","Subcontracted"),args.legend=list(cex=.6,bty="n"))
      plot(t$Ending_inventory,type="o",xlab="Period",ylab="Units",main="Ending inventory")
      if (all(is.na(t$Workforce))) {
        plot(t$Demand,type="o",xlab="Period",ylab="Units",main="Demand")
      } else {
        matplot(cbind(t$Workforce,t$Hired,t$Fired),type="o",col=c("black","grey45","grey65"),
                lty=1:3,pch=1:3,xlab="Period",ylab="Workers",main="Workforce, hires and layoffs")
        legend("topright",c("Workforce","Hires","Layoffs"),col=c("black","grey45","grey65"),lty=1:3,pch=1:3,bty="n",cex=.7)
      }
      barplot(t$Period_cost,names.arg=t$Period,col="grey35",ylab="Currency units",main="Cost by period")
    }, height = function() if (compact_plot("operations")) 850 else 460)
    output$rounded_chart <- renderPlot({
      result <- req(plan())
      table <- result$table
      rounded <- result$rounded$table
      par(mfrow = if (compact_plot("rounded_chart")) c(2, 1) else c(1, 2))
      matplot(cbind(table$Workforce,rounded$Workforce),type="o",col=c("black","grey50"),
              lty=1:2,pch=1:2,xlab="Period",ylab="Workers",main="Workforce")
      legend("topright",c("Original","Rounded-up"),lty=1:2,pch=1:2,bty="n",cex=.75)
      barplot(c(result$cost,result$rounded$cost),names.arg=c("Original","Rounded-up"),
              col=c("grey25","grey65"),ylab="Currency units",main="Total plan cost")
    }, height = function() if (compact_plot("rounded_chart")) 460 else 320)
    output$allocation_plot <- renderPlot({
      table <- req(current()$allocation)
      barplot(table$Continuous_quantity,names.arg=table$Family,col="grey35",ylab="Units",main="Continuous lot allocation")
    })
    output$cost_comparison <- renderPlot({
      table <- current()$comparison
      keep <- table$Feasible & table$Comparable
      validate(need(any(keep),"No comparable feasible plans to chart."))
      par(mar=c(4,11,2,1))
      barplot(rev(table$Total_cost[keep]),names.arg=rev(table$Strategy[keep]),horiz=TRUE,las=1,col="grey35",xlab="Currency units")
    })
    downloads <- c(allocation="allocation",strategies="strategies",plan="plan",rounded="rounded_plan",
                   rounded_periods="rounded_periods",transport="matrix_allocation",transport_steps="transport_steps",
                   transport_comparison="transport_comparison")
    for (key in names(downloads)) local({
      name <- key
      output[[paste0("download_",name)]] <- analysis_csv(paste0(name,".csv"),outputs[[downloads[[name]]]])
    })
    output$download_chart <- analysis_png("aggregate_cumulative.png",function() aggregate_plot(req(plan()$table)))
  })
}
