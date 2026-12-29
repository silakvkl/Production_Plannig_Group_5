inventory_format <- function(x) format(signif(x, 7), trim = TRUE, big.mark = ",", scientific = FALSE)

inventory_metrics <- function(values, units = "") {
  data.frame(Metric = names(values), Value = unname(values), Unit = rep_len(units, length(values)))
}

inventory_eoq_points <- function(policy, cycles) {
  last <- cycles * policy$cycle
  cycle <- policy$cycle
  offset <- policy$receipt_offset
  receipts <- offset + seq.int(0, cycles) * cycle
  receipts <- receipts[receipts <= last]
  x <- c(0, rep(receipts, each = 2), last)
  before <- policy$physical
  final <- if (length(receipts)) policy$buffer + policy$quantity - policy$demand * (last - tail(receipts, 1L)) else before - policy$demand * last
  list(time = x, stock = c(before, rep(c(policy$buffer, policy$buffer + policy$quantity), length(receipts)), final),
       orders = seq.int(0, cycles) * cycle)
}

inventory_epq_points <- function(policy, cycles) {
  start <- seq.int(0, cycles - 1L) * policy$cycle
  time <- c(rbind(start, start + policy$uptime, start + policy$cycle))
  stock <- rep(c(0, policy$maximum, 0), cycles)
  list(time = time, stock = stock, starts = start)
}

inventory_result <- function(key, input, rows = NULL) {
  n <- inventory_format
  message <- NULL
  tables <- list()
  calculations <- ""
  switch(key,
    abc = {
      ans <- inventory_abc(rows, input$cutoff_a, input$cutoff_b)
      a_count <- ans$summary$Items[1L]
      message <- if (a_count == 0L) "Review Class B items first and monitor Class C on the standard schedule." else
        sprintf("Prioritize tighter tracking for %s Class A %s, with routine tracking for other classes.",
                n(a_count), if (a_count == 1L) "item" else "items")
      tables <- list("ABC analysis" = ans$items, "Class summary" = ans$summary)
      calculations <- sprintf("Multiply each annual demand by its unit cost, sort annual dollar values descending, and divide by total annual value %s for each share. Cumulative share up to %s%% is A, up to %s%% is B, and above that is C.", n(ans$total), n(ans$cutoffs[1L]), n(ans$cutoffs[2L]))
    },
    eoq = {
      ans <- inventory_annual_lot(input)
      message <- sprintf("Order %s units when inventory position reaches %s units, about every %s weeks.",
                         n(ans$quantity), n(ans$reorder), n(ans$cycle * 52))
      values <- c("Calculated EOQ" = ans$raw, "Order quantity" = ans$quantity, "Annual demand" = ans$demand,
        "Orders per year" = ans$orders, "Cycle (years)" = ans$cycle, "Cycle (months)" = ans$cycle * 12, "Cycle (weeks)" = ans$cycle * 52,
        "Cycle (working days)" = ans$cycle * ans$days, "Annual ordering cost" = ans$ordering,
        "Annual holding cost" = ans$holding_cost, "Annual inventory cost" = ans$total_cost,
        "Lead-time demand" = ans$raw_reorder, "Reorder point (inventory position)" = ans$reorder,
        "On-hand at reorder, before any simultaneous receipt" = ans$physical, "Outstanding orders before reorder" = ans$pipeline,
        "Outstanding units before reorder" = ans$pipeline * ans$quantity, "Stock buffer from rounding" = ans$buffer)
      if (ans$receipt_at_order) values <- c(values, "On-hand immediately after receipt" = ans$buffer + ans$quantity)
      tables <- list("Order and reorder policy" = inventory_metrics(values))
      calculations <- sprintf("Annual demand = %s × %s = %s. EOQ = √(2 × %s × %s ÷ %s) = %s. Cycle = %s ÷ %s years. Lead-time demand = %s × %s years = %s. Inventory position includes on-hand stock and outstanding units. The annual holding calculation uses the rounded lot and any stock buffer caused by rounding the reorder point.",
        n(as.numeric(input$demand)), n(ans$frequency), n(ans$demand), n(ans$ordering * ans$quantity / ans$demand), n(ans$demand),
        n(ans$holding), n(ans$raw), n(ans$quantity), n(ans$demand), n(ans$demand), n(ans$lead), n(ans$raw_reorder))
    },
    epq = {
      ans <- inventory_annual_lot(input, epq = TRUE)
      message <- sprintf("Produce %s units per run, with about %s working days of production and %s working days between runs.",
                         n(ans$quantity), n(ans$uptime * ans$days), n(ans$downtime * ans$days))
      tables <- list("Production policy" = inventory_metrics(c("Calculated EPQ" = ans$raw, "Production lot" = ans$quantity,
        "Annual production rate" = ans$production, "Annual demand" = ans$demand, "Production uptime (years)" = ans$uptime,
        "Consumption-only downtime (years)" = ans$downtime, "Cycle (years)" = ans$cycle, "Maximum inventory" = ans$maximum,
        "Annual setup cost" = ans$ordering, "Annual holding cost" = ans$holding_cost, "Annual inventory cost" = ans$total_cost)))
      calculations <- sprintf("Annual demand = %s and annual production = %s. The inventory build factor is 1 − %s ÷ %s = %s. EPQ = √(2 × %s × %s ÷ (%s × %s)) = %s. Uptime = lot ÷ production rate. Downtime is cycle time minus uptime. Maximum stock = rounded lot × build factor. Annual holding cost uses half that maximum.",
        n(ans$demand), n(ans$production), n(ans$demand), n(ans$production), n(ans$fraction), n(ans$order_cost), n(ans$demand),
        n(ans$holding), n(ans$fraction), n(ans$raw))
    },
    all_units = {
      ans <- inventory_discount(input, rows)
      best <- ans$table[ans$winner, ]
      message <- sprintf("Order %s units at the %s unit price, about every %s weeks, for an annual cost of %s.",
                         n(best$Order_candidate), n(best$Unit_price), n(best$Order_candidate * 52 / ans$demand), n(best$Annual_total))
      tables <- list("Price-tier candidate comparison" = ans$table)
      calculations <- sprintf("Annual demand = %s and ordering cost = %s. Within each tier, calculate √(2 × demand × ordering cost ÷ holding cost), round up within its quantity bounds, and sum ordering, holding and purchase costs at the valid whole-unit quantity. The selected tier has the lowest annual total among those candidates.", n(ans$demand), n(ans$setup))
    },
    newsvendor = {
      ans <- inventory_newsvendor(input, rows)
      message <- sprintf("At the start of each selling period, order %s units to bring available stock to %s units under the selected demand model.",
                         n(ans$amount), n(ans$available))
      if (!ans$amount) {
        message <- sprintf("Place no order at the start of the selling period because existing stock of %s meets the target of %s units.",
                           n(ans$starting), n(ans$target))
      }
      tables <- list("Single-period policy" = inventory_metrics(c("Overage cost" = ans$over, "Underage cost" = ans$under,
        "Critical ratio" = ans$ratio, "Calculated stock target" = ans$raw, "Rounded stock target" = ans$target, "Starting inventory" = ans$starting,
        "Order quantity" = ans$amount, "Available stock after ordering" = ans$available, "Expected leftover units" = ans$leftover,
        "Expected shortage units" = ans$shortage, "Expected overage cost" = ans$expected_overage_cost, "Expected underage cost" = ans$expected_underage_cost,
        "Expected mismatch cost per period" = ans$total)))
      if (!is.null(ans$distribution)) tables[["Demand probabilities and cost contributions"]] <- ans$distribution
      calculations <- sprintf("Overage = %s − %s = %s. Underage = %s − %s + %s = %s. Critical ratio = %s ÷ (%s + %s) = %s. %s Rounded target − starting inventory, floored at zero, gives the order. Expected cost uses the actual stock available after that order.",
        n(ans$purchase), n(ans$salvage), n(ans$over), n(ans$selling), n(ans$purchase), n(ans$penalty), n(ans$under),
        n(ans$under), n(ans$under), n(ans$over), n(ans$ratio),
        if (is.null(ans$distribution)) sprintf("The normal quantile uses mean %s and standard deviation %s.", n(ans$mean), n(ans$sd)) else
          "Choose the first demand where the cumulative probability reaches the ratio.")
    }
  )
  list(policy = message, details = calculations, tables = tables, info = ans)
}

inventory_plot <- function(key, result, cycles = 3L) {
  ans <- result$info
  palette <- c("#0a625a", "#215880", "#8d493d", "#696969")
  switch(key,
    abc = {
      rows <- ans$items
      i <- seq_len(nrow(rows))
      plot(NA, xlim = c(.5, max(i) + .5), ylim = c(0, 100), xlab = "Item rank", ylab = "Percent of annual dollar volume")
      grid(col = "grey91")
      rect(i - .42, 0, i + .42, rows$Percent_of_total, col = palette[match(rows$Class, c("A","B","C"))], border = NA)
      lines(i, rows$Cumulative_percent, type = "o", pch = if (length(i) <= 40L) 16 else NA, col = "grey25", lwd = 2, cex = .6)
      abline(h = ans$cutoffs, lty = 3, col = "#8d493d")
      legend("topleft", c("Cumulative share", "Class A", "Class B", "Class C"), col = c("grey25", palette[1:3]),
             lty = c(1,NA,NA,NA), pch = c(16,15,15,15), bty = "n", cex = .72)
    },
    eoq = {
      series <- inventory_eoq_points(ans, cycles)
      plot(series$time * 52, series$stock, type = "l", lwd = 2, col = palette[1L],
           xlab = "Weeks since first order", ylab = "On-hand units", ylim = c(0, ans$buffer + ans$quantity))
      abline(v = series$orders * 52, lty = 3, col = "grey65")
      points(series$orders * 52, rep(ans$physical, length(series$orders)), pch = 17, col = palette[3L])
      legend("topright", c("Physical stock", "Place order"), col = palette[c(1,3)], lty = c(1,NA), pch = c(NA,17), bty = "n", cex = .72)
    },
    epq = {
      series <- inventory_epq_points(ans, cycles)
      plot(series$time * ans$days, series$stock, type = "n", xlab = "Working days", ylab = "On-hand units")
      for (start in series$starts) {
        segments(start * ans$days, 0, (start + ans$uptime) * ans$days, ans$maximum, col = palette[1L], lwd = 2)
        segments((start + ans$uptime) * ans$days, ans$maximum, (start + ans$cycle) * ans$days, 0,
                 col = palette[2L], lwd = 2, lty = 2)
      }
      legend("topright", c("Produce and consume", "Consume only"), col = palette[1:2], lty = 1:2, bty = "n", cex = .72)
    },
    all_units = {
      tiers <- ans$table
      limit <- max(2, tiers$Order_candidate, tiers$Minimum_quantity) * 1.65
      lines <- lapply(seq_len(nrow(tiers)), function(i) {
        x <- seq(max(1, tiers$Minimum_quantity[i]), min(limit, tiers$Upper_bound_exclusive[i] - 1), length.out = 80L)
        data.frame(x = x, y = ans$setup * ans$demand / x + tiers$Holding_per_unit_year[i] * x / 2 + ans$demand * tiers$Unit_price[i])
      })
      y <- range(c(tiers$Annual_total, unlist(lapply(lines, function(line) line$y))))
      # Low-quantity ordering cost may be much larger than the candidate costs.
      plot(NA, xlim = c(0, limit), ylim = y, xlab = "Whole units ordered", ylab = "Total annual cost", log = "y")
      grid(col = "grey91")
      for (i in seq_along(lines)) graphics::lines(lines[[i]], col = palette[(i - 1L) %% length(palette) + 1L], lwd = 2)
      points(tiers$Order_candidate, tiers$Annual_total, pch = 21, bg = "white")
      points(tiers$Order_candidate[ans$winner], tiers$Annual_total[ans$winner], pch = 19, col = "#9b343c", cex = 1.25)
    },
    newsvendor = {
      if (is.null(ans$distribution)) {
        x <- seq(min(0, ans$mean - 4 * ans$sd), max(ans$available, ans$mean + 4 * ans$sd), length.out = 200)
        plot(x, stats::dnorm(x, ans$mean, ans$sd), type = "l", lwd = 2, col = palette[1L],
             xlab = "Demand in selling period", ylab = "Probability density")
      } else {
        rows <- ans$distribution
        plot(rows$Demand, rows$Probability, type = "h", lwd = 3, col = palette[1L],
             xlim = range(c(rows$Demand, ans$target, ans$available)), xlab = "Demand in selling period", ylab = "Probability")
        points(rows$Demand, rows$Probability, pch = 16, col = palette[1L], cex = .65)
      }
      abline(v = ans$target, lwd = 2, col = palette[3L], lty = 2)
      if (ans$available != ans$target) abline(v = ans$available, col = palette[2L], lty = 3)
      legend("topright", c("Rounded stock target", if (ans$available != ans$target) "Available stock"),
             col = palette[c(3L,2L)], lty = c(2,3), bty = "n", cex = .72)
    }
  )
}

inventory_plot_value <- function(key, result, x) {
  ans <- result$info
  n <- inventory_format
  switch(key,
    abc = {
      i <- as.integer(round(x))
      if (is.na(i) || i < 1L || i > nrow(ans$items)) return(NULL)
      row <- ans$items[i, ]
      sprintf("%s · Class %s · annual value %s · cumulative %s%%", row$Item_code, row$Class,
              n(row$Annual_dollar_volume), n(row$Cumulative_percent))
    },
    eoq = {
      if (x < 0) return(NULL)
      t <- x / 52
      elapsed <- (t - ans$receipt_offset) %% ans$cycle
      sprintf("Week %s · about %s units on hand", n(x), n(ans$buffer + ans$quantity - elapsed * ans$demand))
    },
    epq = {
      if (x < 0) return(NULL)
      elapsed <- (x / ans$days) %% ans$cycle
      producing <- elapsed < ans$uptime
      units <- if (producing) elapsed * (ans$production - ans$demand) else ans$maximum - (elapsed - ans$uptime) * ans$demand
      sprintf("Working day %s · %s · about %s units on hand", n(x), if (producing) "Production running" else "Consumption only", n(units))
    },
    all_units = {
      q <- round(x)
      if (q < 1) return(NULL)
      tier <- findInterval(q, ans$table$Minimum_quantity)
      row <- ans$table[tier, ]
      total <- ans$setup * ans$demand / q + row$Holding_per_unit_year * q / 2 + ans$demand * row$Unit_price
      sprintf("%s units · unit price %s · annual cost %s", n(q), n(row$Unit_price), n(total))
    },
    newsvendor = {
      p <- if (is.null(ans$distribution)) stats::pnorm(x, ans$mean, ans$sd) else
        sum(ans$distribution$Probability[ans$distribution$Demand <= x])
      sprintf("Demand at or below %s · cumulative probability %s%%", n(x), n(100 * p))
    }
  )
}
