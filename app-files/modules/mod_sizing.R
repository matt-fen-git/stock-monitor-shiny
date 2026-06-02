# =============================================================================
# mod_sizing.R  —  Position Sizing Calculator Tab
# Phase 2: Kelly + Volatility-Targeted sizing with backtest integration
# =============================================================================

mod_sizing_UI <- function(id) {
  ns <- NS(id)

  fluidPage(
    fluidRow(
      column(4,
        wellPanel(
          style = "background:#151b3d; border:1px solid #2a3150;",
          h4("Position Sizing Calculator", style = "color:#00d4ff;"),

          numericInput(ns("portfolio_value"), "Portfolio Value ($)",
                       value = 100000, min = 1000, step = 5000),

          selectizeInput(ns("symbol"), "Symbol",
                         choices = names(stock_data_list),
                         options = list(placeholder = "e.g. AAPL")),

          sliderInput(ns("target_daily_vol"), "Daily Vol Target (% of portfolio)",
                      min = 0.25, max = 3, value = 1, step = 0.25, post = "%"),

          sliderInput(ns("max_position_pct"), "Max Position Size (% of portfolio)",
                      min = 1, max = 10, value = 5, step = 0.5, post = "%"),

          hr(style = "border-color:#2a3150;"),
          h5("Override with Backtest Stats (optional)", style = "color:#90ed7d;"),
          p("If you've run a backtest, enter the stats below to enable Kelly sizing.",
            style = "color:#b0b3b8; font-size:11px;"),

          numericInput(ns("bt_win_rate"),   "Backtest Win Rate (0-1)",   value = NA, min = 0, max = 1, step = 0.01),
          numericInput(ns("bt_avg_win"),    "Avg Win % (e.g. 0.12)",     value = NA, min = 0, step = 0.01),
          numericInput(ns("bt_avg_loss"),   "Avg Loss % (e.g. 0.04)",    value = NA, min = 0, step = 0.01),

          actionButton(ns("compute"), "Calculate Position Size",
                       class = "btn-primary", style = "width:100%; margin-top:10px;")
        )
      ),

      column(8,
        uiOutput(ns("sizing_output")),

        div(style = "background:#151b3d; border:1px solid #2a3150; border-radius:8px; padding:15px; margin-top:16px;",
          h4("Sizing Method Explained", style = "color:#00d4ff;"),
          HTML("
            <p style='color:#b0b3b8;'>
              <strong style='color:#e8eaed;'>Volatility-Targeted Sizing</strong> sizes your position so
              that one day of stock movement equals your daily vol target (e.g. 1% of your portfolio).
              This automatically reduces size during volatile regimes — exactly when you want smaller bets.
            </p>
            <p style='color:#b0b3b8;'>
              <strong style='color:#e8eaed;'>Half-Kelly Criterion</strong> computes the mathematically
              optimal bet fraction from your historical win rate and win/loss ratio, then halves it.
              Full Kelly is theoretically optimal but causes catastrophic drawdowns in practice
              due to estimation error in win rates.
            </p>
            <p style='color:#ffa502;'>
              <strong>Final size = min(Vol-Target, Half-Kelly).</strong>
              We take the more conservative of the two. Position is also hard-capped at your
              max position % to prevent concentration.
            </p>
          ")
        )
      )
    )
  )
}

mod_sizing_Server <- function(id) {
  moduleServer(id, function(input, output, session) {
    ns <- session$ns

    sizing_result <- reactiveVal(NULL)

    observeEvent(input$compute, {
      req(input$symbol %in% names(stock_data_list))

      sym_xts <- stock_data_list[[input$symbol]]
      if (inherits(sym_xts, "data.frame")) {
        sym_xts <- xts(sym_xts[, -(1:3)], order.by = as.Date(sym_xts$Date))
      }

      bt_stats <- if (!is.na(input$bt_win_rate) && !is.na(input$bt_avg_win) && !is.na(input$bt_avg_loss)) {
        list(
          win_rate     = input$bt_win_rate,
          avg_win_pct  = input$bt_avg_win,
          avg_loss_pct = input$bt_avg_loss
        )
      } else NULL

      result <- compute_position_size(
        symbol_xts       = sym_xts,
        portfolio_value  = input$portfolio_value,
        backtest_stats   = bt_stats,
        target_daily_vol = input$target_daily_vol / 100,
        max_position_pct = input$max_position_pct / 100
      )
      sizing_result(result)
    })

    output$sizing_output <- renderUI({
      r <- sizing_result()
      if (is.null(r)) {
        return(div(style = "text-align:center; color:#b0b3b8; padding:60px;",
                   h4("Enter parameters and click Calculate")))
      }
      if (!is.null(r$error)) {
        return(div(style = "color:#ff4757; padding:20px;", h4(r$error)))
      }

      big_card <- function(label, value, subtitle = "", color = "#00d4ff") {
        div(
          style = "background:#1a2142; border:1px solid #2a3150; border-radius:10px;
                   padding:24px; text-align:center; margin-bottom:16px;",
          div(label,    style = "color:#b0b3b8; font-size:12px; text-transform:uppercase; margin-bottom:4px;"),
          div(value,    style = paste0("color:", color, "; font-size:36px; font-weight:700;")),
          div(subtitle, style = "color:#7a7a7a; font-size:12px; margin-top:6px;")
        )
      }

      fluidRow(
        column(4, big_card("Recommended Shares",
                           format(r$recommended_shares, big.mark = ","),
                           paste0("Method: ", r$method), "#00ff88")),
        column(4, big_card("Dollar Exposure",
                           paste0("$", format(r$dollar_exposure, big.mark = ",", nsmall = 2)),
                           paste0(round(r$pct_of_portfolio * 100, 1), "% of portfolio"))),
        column(4, big_card("Stock Annual Vol",
                           paste0(round(r$annual_vol * 100, 1), "%"),
                           "Historical 1yr annualised", "#ffa502"))
      ),

      if (!is.na(r$kelly_fraction)) {
        fluidRow(
          column(6,
            div(style = "background:#1a2142; border:1px solid #2a3150; border-radius:8px; padding:16px;",
              h5("Vol-Target Sizing", style = "color:#00d4ff;"),
              p(paste("Shares:", format(r$vol_target_shares, big.mark = ",")), style = "color:#e8eaed;"),
              p(paste("Dollar:", paste0("$", format(r$vol_target_shares * r$current_price, big.mark = ",", nsmall = 0, digits = 0))), style = "color:#e8eaed;")
            )
          ),
          column(6,
            div(style = "background:#1a2142; border:1px solid #2a3150; border-radius:8px; padding:16px;",
              h5("Half-Kelly Sizing", style = "color:#90ed7d;"),
              p(paste("Fraction:", paste0(round(r$kelly_fraction * 100, 1), "%")), style = "color:#e8eaed;"),
              p(paste("Shares:",   format(r$kelly_shares, big.mark = ",")),        style = "color:#e8eaed;")
            )
          )
        )
      }
    })
  })
}
