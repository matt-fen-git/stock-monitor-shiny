# =============================================================================
# mod_risk.R  —  Risk Monitor Tab
# Phase 3: VaR / CVaR, rolling Sharpe, correlation heatmap,
#          drawdown chart, daily halt gate
# =============================================================================

mod_risk_UI <- function(id) {
  ns <- NS(id)

  fluidPage(
    # Top row: halt gate + VaR summary
    uiOutput(ns("halt_banner")),

    fluidRow(
      column(3,
        wellPanel(
          style = "background:#151b3d; border:1px solid #2a3150;",
          h4("Risk Settings", style = "color:#00d4ff;"),

          numericInput(ns("portfolio_value"), "Portfolio Value ($)",
                       value = 100000, min = 1000, step = 5000),

          numericInput(ns("open_value"), "Portfolio Value at Open ($)",
                       value = 100000, min = 1000, step = 1000),

          sliderInput(ns("halt_threshold"), "Daily Loss Halt Gate (%)",
                      min = 0.5, max = 5, value = 2, step = 0.25, post = "%"),

          sliderInput(ns("var_confidence"), "VaR Confidence Level (%)",
                      min = 90, max = 99, value = 95, step = 1, post = "%"),

          hr(style = "border-color:#2a3150;"),
          h5("Portfolio Positions", style = "color:#90ed7d;"),
          p("Enter comma-separated symbols for correlation & VaR analysis",
            style = "color:#b0b3b8; font-size:11px;"),
          textInput(ns("position_symbols"), "Symbols (e.g. AAPL,MSFT,NVDA)",
                    value = "AAPL,MSFT,GOOGL"),
          actionButton(ns("compute_risk"), "Compute Risk Metrics",
                       class = "btn-primary", style = "width:100%;")
        )
      ),

      column(9,
        # VaR / CVaR cards
        uiOutput(ns("var_cards")),

        # Rolling Sharpe chart
        div(style = "background:#151b3d; border:1px solid #2a3150; border-radius:8px; padding:15px; margin-bottom:16px;",
          h4("Rolling 90-Day Sharpe Ratio", style = "color:#00d4ff;"),
          highchartOutput(ns("sharpe_chart"), height = "260px")
        ),

        # Correlation heatmap
        div(style = "background:#151b3d; border:1px solid #2a3150; border-radius:8px; padding:15px; margin-bottom:16px;",
          h4("Correlation Matrix", style = "color:#00d4ff;"),
          p("Pairs with \u03c1 > 0.7 flagged in red — high correlation reduces true diversification.",
            style = "color:#b0b3b8; font-size:12px;"),
          highchartOutput(ns("corr_heatmap"), height = "320px"),
          uiOutput(ns("high_corr_warnings"))
        ),

        # Drawdown chart
        div(style = "background:#151b3d; border:1px solid #2a3150; border-radius:8px; padding:15px;",
          h4("Drawdown Analysis", style = "color:#00d4ff;"),
          highchartOutput(ns("drawdown_chart"), height = "240px")
        )
      )
    )
  )
}

mod_risk_Server <- function(id) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    risk_data <- reactiveVal(NULL)

    # --- Compute all risk metrics ------------------------------------------
    observeEvent(input$compute_risk, {
      symbols <- trimws(strsplit(input$position_symbols, ",")[[1]])
      symbols <- symbols[symbols %in% names(stock_data_list)]
      req(length(symbols) >= 1)

      withProgress(message = "Computing risk metrics ...", {
        returns_list <- map(symbols, function(sym) {
          xts_data <- stock_data_list[[sym]]
          if (inherits(xts_data, "data.frame")) {
            xts_data <- xts(xts_data[, -(1:3)], order.by = as.Date(xts_data$Date))
          }
          as.numeric(na.omit(ROC(Cl(xts_data), n = 1)))
        })
        names(returns_list) <- symbols

        # Align return vectors to same length (shortest)
        min_len  <- min(sapply(returns_list, length))
        ret_mat  <- do.call(cbind, lapply(returns_list, tail, min_len))
        colnames(ret_mat) <- symbols

        # Equal-weight portfolio returns
        weights         <- rep(1 / length(symbols), length(symbols))
        portfolio_rets  <- as.numeric(ret_mat %*% weights)

        # VaR & CVaR
        var_result <- compute_var(portfolio_rets, input$portfolio_value,
                                  input$var_confidence / 100)

        # Rolling Sharpe
        roll_shr <- rolling_sharpe(portfolio_rets, window = 90)

        # Correlation
        corr_result <- if (length(symbols) >= 2) {
          compute_correlation_matrix(ret_mat)
        } else list(matrix = NULL, high_corr_pairs = tibble())

        # Drawdown on portfolio equity
        equity  <- input$portfolio_value * cumprod(1 + portfolio_rets)
        dd_res  <- compute_drawdown(equity)

        # Halt gate
        halt <- check_halt_gate(
          input$portfolio_value,
          input$open_value,
          input$halt_threshold / 100
        )

        risk_data(list(
          symbols        = symbols,
          var_result     = var_result,
          roll_sharpe    = roll_shr,
          portfolio_rets = portfolio_rets,
          corr_result    = corr_result,
          drawdown       = dd_res,
          equity         = equity,
          halt           = halt
        ))
      })
    })

    # --- Halt banner --------------------------------------------------------
    output$halt_banner <- renderUI({
      rd <- risk_data()
      if (is.null(rd)) return(NULL)
      h <- rd$halt
      if (h$halted) {
        div(
          style = "background:rgba(255,71,87,0.15); border:2px solid #ff4757;
                   border-radius:8px; padding:16px; margin-bottom:16px; text-align:center;",
          h3("\u26a0 TRADING HALT ACTIVE", style = "color:#ff4757; margin:0;"),
          p(paste0("Daily P&L: ", round(h$daily_pnl_pct * 100, 2),
                   "% — exceeds ", round(h$threshold * 100, 1), "% halt threshold."),
            style = "color:#e8eaed; margin:6px 0 0 0;")
        )
      } else {
        div(
          style = "background:rgba(0,255,136,0.08); border:1px solid #00ff88;
                   border-radius:8px; padding:12px; margin-bottom:16px; text-align:center;",
          h5(paste0("\u2705 Trading Active — Daily P&L: ",
                    round(h$daily_pnl_pct * 100, 2), "%"),
             style = "color:#00ff88; margin:0;")
        )
      }
    })

    # --- VaR cards ----------------------------------------------------------
    output$var_cards <- renderUI({
      rd <- risk_data()
      if (is.null(rd)) return(div(style="text-align:center;color:#b0b3b8;padding:40px;",
                                   h4("Enter positions and click Compute Risk Metrics")))
      v <- rd$var_result
      conf_pct <- round(v$confidence * 100, 0)

      card <- function(label, value, sub = "", col = "#ff4757") {
        div(style = "background:#1a2142; border:1px solid #2a3150; border-radius:8px;
                     padding:16px; text-align:center; margin-bottom:16px;",
          div(label, style = "color:#b0b3b8; font-size:11px; text-transform:uppercase;"),
          div(value, style = paste0("color:", col, "; font-size:26px; font-weight:700;")),
          div(sub,   style = "color:#7a7a7a; font-size:11px;")
        )
      }

      fluidRow(
        column(3, card(paste0("VaR (", conf_pct, "%)"),
                       paste0(round(v$var_pct * 100, 2), "%"),
                       paste0("$", format(a