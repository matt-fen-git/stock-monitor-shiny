# =============================================================================
# mod_backtest.R  —  Backtesting Tab
# Phase 1: Run walk-forward backtests, view equity curves, trade logs,
#          performance stats, Monte Carlo confidence bands, parameter sweep
# =============================================================================

mod_backtest_UI <- function(id) {
  ns <- NS(id)

  fluidPage(
    fluidRow(
      # --- Controls sidebar ---
      column(3,
        wellPanel(
          style = "background:#151b3d; border:1px solid #2a3150;",
          h4("Backtest Parameters", style = "color:#00d4ff;"),

          selectizeInput(ns("symbol"), "Symbol",
                         choices = names(stock_data_list),
                         options = list(placeholder = "e.g. AAPL")),

          sliderInput(ns("entry_z"), "Entry Z-Score Threshold",
                      min = -4, max = -1, value = -2, step = 0.25),

          sliderInput(ns("stop_loss"), "Stop Loss (%)",
                      min = 1, max = 15, value = 5, step = 0.5,
                      post = "%"),

          sliderInput(ns("take_profit"), "Take Profit (%)",
                      min = 5, max = 40, value = 15, step = 1,
                      post = "%"),

          sliderInput(ns("hold_days"), "Max Hold Days",
                      min = 5, max = 60, value = 20, step = 5),

          numericInput(ns("capital"), "Initial Capital ($)",
                       value = 10000, min = 1000, step = 1000),

          hr(style = "border-color:#2a3150;"),
          h5("Walk-Forward Settings", style = "color:#90ed7d;"),

          sliderInput(ns("train_years"), "Training Window (years)",
                      min = 1, max = 5, value = 2, step = 1),

          sliderInput(ns("test_years"), "Test Window (years)",
                      min = 1, max = 2, value = 1, step = 1),

          hr(style = "border-color:#2a3150;"),
          actionButton(ns("run_bt"),   "▶ Run Backtest",      class = "btn-primary",  style = "width:100%; margin-bottom:8px;"),
          actionButton(ns("run_wf"),   "▶ Walk-Forward",      class = "btn-success",  style = "width:100%; margin-bottom:8px;"),
          actionButton(ns("run_mc"),   "▶ Monte Carlo",       class = "btn-warning",  style = "width:100%; margin-bottom:8px;"),
          actionButton(ns("run_sweep"),"▶ Parameter Sweep",   class = "btn-info",     style = "width:100%;")
        )
      ),

      # --- Main output area ---
      column(9,

        # Stat cards row
        uiOutput(ns("stat_cards")),

        # Equity curve
        div(style = "background:#151b3d; border:1px solid #2a3150; border-radius:8px; padding:15px; margin-bottom:16px;",
          h4("Equity Curve", style = "color:#00d4ff;"),
          highchartOutput(ns("equity_chart"), height = "320px")
        ),

        # Walk-forward equity by fold
        uiOutput(ns("wf_panel")),

        # Monte Carlo output
        uiOutput(ns("mc_panel")),

        # Parameter sweep heatmap
        uiOutput(ns("sweep_panel")),

        # Trade log
        div(style = "background:#151b3d; border:1px solid #2a3150; border-radius:8px; padding:15px;",
          h4("Trade Log", style = "color:#00d4ff;"),
          DT::DTOutput(ns("trade_log"))
        )
      )
    )
  )
}

mod_backtest_Server <- function(id) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    bt_result <- reactiveVal(NULL)
    wf_result <- reactiveVal(NULL)
    mc_result <- reactiveVal(NULL)
    sw_result <- reactiveVal(NULL)

    # --- Run standard backtest -----------------------------------------------
    observeEvent(input$run_bt, {
      req(input$symbol %in% names(stock_data_list))
      withProgress(message = paste("Backtesting", input$symbol, "..."), {
        sym_xts  <- stock_data_list[[input$symbol]]
        # Convert tibble -> xts if needed
        if (inherits(sym_xts, "data.frame")) {
          sym_xts <- xts(sym_xts[, -(1:3)], order.by = as.Date(sym_xts$Date))
        }
        result <- run_backtest(
          symbol_xts      = sym_xts,
          symbol_name     = input$symbol,
          entry_z         = input$entry_z,
          stop_loss_pct   = input$stop_loss   / 100,
          take_profit_pct = input$take_profit / 100,
          max_hold_days   = input$hold_days,
          initial_capital = input$capital
        )
        bt_result(result)
      })
    })

    # --- Walk-forward backtest -----------------------------------------------
    observeEvent(input$run_wf, {
      req(input$symbol %in% names(stock_data_list))
      withProgress(message = "Running walk-forward backtest ...", {
        sym_xts <- stock_data_list[[input$symbol]]
        if (inherits(sym_xts, "data.frame")) {
          sym_xts <- xts(sym_xts[, -(1:3)], order.by = as.Date(sym_xts$Date))
        }
        result <- walk_forward_backtest(
          symbol_xts      = sym_xts,
          symbol_name     = input$symbol,
          train_years     = input$train_years,
          test_years      = input$test_years,
          entry_z         = input$entry_z,
          stop_loss_pct   = input$stop_loss   / 100,
          take_profit_pct = input$take_profit / 100,
          max_hold_days   = input$hold_days
        )
        wf_result(result)
        bt_result(result)  # also update main stats
      })
    })

    # --- Monte Carlo ---------------------------------------------------------
    observeEvent(input$run_mc, {
      req(!is.null(bt_result()), nrow(bt_result()$trades) > 0)
      withProgress(message = "Running 1000 Monte Carlo simulations ...", {
        mc <- monte_carlo_backtest(
          trades          = bt_result()$trades,
          initial_capital = input$capital,
          n_sims          = 1000
        )
        mc_result(mc)
      })
    })

    # --- Parameter sweep -----------------------------------------------------
    observeEvent(input$run_sweep, {
      req(input$symbol %in% names(stock_data_list))
      withProgress(message = "Running parameter sweep (64 combinations) ...", {
        sym_xts <- stock_data_list[[input$symbol]]
        if (inherits(sym_xts, "data.frame")) {
          sym_xts <- xts(sym_xts[, -(1:3)], order.by = as.Date(sym_xts$Date))
        }
        result <- parameter_sweep(
          symbol_xts    = sym_xts,
          symbol_name   = input$symbol,
          max_hold_days = input$hold_days
        )
        sw_result(result)
      })
    })

    # --- Stat cards ----------------------------------------------------------
    output$stat_cards <- renderUI({
      res <- bt_result()
      if (is.null(res)) {
        return(div(style = "text-align:center; color:#b0b3b8; padding:40px;",
                   h4("Configure parameters and click \u25b6 Run Backtest")))
      }
      s <- res$stats
      if (is.null(s) || (s$n_trades %||% 0) == 0) {
        return(div(style = "text-align:center; color:#ffa502; padding:20px;",
                   h4("No trades generated with these parameters. Try a less strict entry z-score.")))
      }

      stat_card <- function(label, value, color = "#00d4ff") {
        div(style = "display:inline-block; width:160px; margin:6px;
                     background:#1a2142; border:1px solid #2a3150;
                     border-radius:8px; padding:12px; text-align:center;",
          div(label, style = "color:#b0b3b8; font-size:11px; text-transform:uppercase;"),
          div(value, style = paste0("color:", color, "; font-size:22px; font-weight:700;"))
        )
      }

      ret_col  <- if (!is.na(s$total_return) && s$total_return >= 0) "#00ff88" else "#ff4757"
      shr_col  <- if (!is.na(s$sharpe)        && s$sharpe >= 1)       "#00ff88"
                  else if (!is.na(s$sharpe)   && s$sharpe >= 0)       "#ffa502" else "#ff4757"
      dd_col   <- if (!is.na(s$max_drawdown)  && s$max_drawdown > -0.10) "#00ff88" else "#ff4757"

      div(style = "margin-bottom:16px;",
        stat_card("Trades",        s$n_trades),
        stat_card("Total Return",  paste0(round((s$total_return %||% 0) * 100, 1), "%"), ret_col),
        stat_card("Sharpe",        s$sharpe     %||% "N/A", shr_col),
        stat_card("Sortino",       s$sortino    %||% "N/A"),
        stat_card("Calmar",        s$calmar     %||% "N/A"),
        stat_card("Max Drawdown",  paste0(round((s$max_drawdown %||% 0) * 100, 1), "%"), dd_col),
        stat_card("Win Rate",      paste0(round((s$win_rate %||% 0) * 100, 1), "%")),
        stat_card("Profit Factor", s$profit_factor %||% "N/A"),
        stat_card("Avg Hold Days", s$avg_hold_days %||% "N/A")
      )
    })

    # --- Equity curve --------------------------------------------------------
    output$equity_chart <- renderHighchart({
      res <- bt_result()
      req(!is.null(res), nrow(res$trades) > 0)

      trades   <- res$trades %>% arrange(entry_date)
      cap      <- input$capital
      equity   <- cap * cumprod(1 + trades$pnl_pct)
      buy_hold <- cap * (1 + cumsum(trades$pnl_pct))  # simple for comparison

      dates_ms <- datetime_to_timestamp(as.POSIXct(trades$exit_date))

      highchart(type = "stock") %>%
        hc_chart(backgroundColor = "#0a0e27") %>%
        hc_add_series(name = "Strategy Equity",
                      data = list_parse2(data.frame(x = dates_ms, y = round(equity, 2))),
                      type = "line", color = "#00ff88") %>%
        hc_add_series(name = "Starting Capital",
                      data = list_parse2(data.frame(x = dates_ms, y = rep(cap, length(equity)))),
                      type = "line", color = "#ff4757", dashStyle = "Dash", lineWidth = 1) %>%
        hc_title(text = paste("Equity Curve —", input$symbol),
                 style = list(color = "#e8eaed")) %>%
        hc_tooltip(valuePrefix = "$", valueDecimals = 2) %>%
        hc_add_theme(hc_theme(
          chart = list(backgroundColor = "#151b3d"),
          yAxis = list(gridLineColor = "#2a3150",
                       labels = list(style = list(color = "#e8eaed"))),
          xAxis = list(labels = list(style = list(color = "#e8eaed")))
        ))
    })

    # --- Walk-forward panel --------------------------------------------------
    output$wf_panel <- renderUI({
      wf <- wf_result()
      if (is.null(wf) || nrow(wf$trades) == 0) return(NULL)

      fold_summary <- wf$trades %>%
        group_by(fold_label) %>%
        summarise(
          n_trades     = n(),
          total_return = round(prod(1 + pnl_pct) - 1, 4),
          win_rate     = round(mean(pnl_pct > 0), 3),
          .groups = "drop"
        )

      div(style = "background:#151b3d; border:1px solid #2a3150; border-radius:8px; padding:15px; margin-bottom:16px;",
        h4("Walk-Forward Results by Fold", style = "color:#90ed7d;"),
        renderTable(fold_summary, striped = TRUE)
      )
    })

    # --- Monte Carlo panel ---------------------------------------------------
    output$mc_panel <- renderUI({
      mc <- mc_result()
      if (is.null(mc)) return(NULL)

      div(style = "background:#151b3d; border:1px solid #2a3150; border-radius:8px; padding:15px; margin-bottom:16px;",
        h4("Monte Carlo Simulation (1,000 runs)", style = "color:#ffa502;"),
        fluidRow(
          column(3, div(style = "text-align:center;",
            div("Median Return",  style = "color:#b0b3b8; font-size:11px;"),
            div(paste0(round(mc$median_return * 100, 1), "%"), style = "color:#00ff88; font-size:24px; font-weight:700;"))),
          column(3, div(style = "text-align:center;",
            div("5th Pct Return", style = "color:#b0b3b8; font-size:11px;"),
            div(paste0(round(mc$p05_return * 100, 1), "%"), style = "color:#ff4757; font-size:24px; font-weight:700;"))),
          column(3, div(style = "text-align:center;",
            div("95th Pct Return", style = "color:#b0b3b8; font-size:11px;"),
            div(paste0(round(mc$p95_return * 100, 1), "%"), style = "color:#00d4ff; font-size:24px; font-weight:700;"))),
          column(3, div(style = "text-align:center;",
            div("Prob. of Profit", style = "color:#b0b3b8; font-size:11px;"),
            div(paste0(round(mc$prob_profit * 100, 0), "%"),
                style = paste0("color:", if (mc$prob_profit > 0.6) "#00ff88" else "#ffa502", "; font-size:24px; font-weight:700;"))))
        )
      )
    })

    # --- Parameter sweep panel -----------------------------------------------
    output$sweep_panel <- renderUI({
      sw <- sw_result()
      if (is.null(sw) || nrow(sw) == 0) return(NULL)

      top10 <- head(sw, 10) %>%
        mutate(
          total_return  = paste0(round(total_return  * 100, 1), "%"),
          win_rate      = paste0(round(win_rate      * 100, 1), "%"),
          max_drawdown  = paste0(round(max_drawdown  * 100, 1), "%")
        )

      div(style = "background:#151b3d; border:1px solid #2a3150; border-radius:8px; padding:15px; margin-bottom:16px;",
        h4("Parameter Sweep — Top 10 by Sharpe", style = "color:#00d4ff;"),
        p("Explore robust parameter regions. Avoid cherry-picking the single best row — look for clusters.",
          style = "color:#b0b3b8; font-size:12px;"),
        renderTable(top10, striped = TRUE)
      )
    })

    # --- Trade log -----------------------------------------------------------
    output$trade_log <- DT::renderDT({
      res <- bt_result()
      if (is.null(res) || nrow(res$trades) == 0) return(DT::datatable(data.frame(Message = "No trades yet")))

      trades <- res$trades %>%
        arrange(desc(entry_date)) %>%
        mutate(
          pnl_pct   = paste0(round(pnl_pct   * 100, 2), "%"),
          pnl_dollar = paste0("$", formatC(pnl_dollar, format = "f", digits = 2, big.mark = ","))
        )

      DT::datatable(
        trades,
        options = list(
          pageLength = 15,
          dom        = "Bfrtip",
          scrollX    = TRUE,
          columnDefs = list(list(className = "dt-center", targets = "_all"))
        ),
        rownames = FALSE
      ) %>%
        DT::formatStyle(
          "exit_type",
          backgroundColor = DT::styleEqual(
            c("Stop", "Target", "Time"),
            c("rgba(255,71,87,0.2)", "rgba(0,255,136,0.2)", "rgba(255,165,0,0.15)")
          )
        )
    })

  })
}
