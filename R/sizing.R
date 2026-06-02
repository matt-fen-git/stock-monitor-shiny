# =============================================================================
# R/sizing.R
# Position sizing engine — Kelly Criterion + Volatility Targeting
# =============================================================================

# -----------------------------------------------------------------------------
# kelly_size()
# Computes the Kelly fraction from historical win/loss stats.
# Always use HALF-Kelly in practice — full Kelly is theoretically optimal
# but practically leads to catastrophic drawdowns due to estimation error.
# -----------------------------------------------------------------------------
kelly_size <- function(win_rate, avg_win_pct, avg_loss_pct) {
  if (is.na(win_rate) || is.na(avg_win_pct) || is.na(avg_loss_pct)) return(0)
  if (avg_loss_pct <= 0) return(0)

  b             <- avg_win_pct / avg_loss_pct   # win/loss ratio
  full_kelly    <- (b * win_rate - (1 - win_rate)) / b
  half_kelly    <- full_kelly * 0.5             # Half-Kelly for safety

  # Clamp: never size more than 25% of portfolio, never go short via Kelly
  max(0, min(half_kelly, 0.25))
}

# -----------------------------------------------------------------------------
# vol_target_size()
# Sizes position so that 1 day of stock volatility = target_vol of portfolio.
# Industry standard at quant funds: 1-2% daily portfolio vol per position.
# Automatically reduces size during high-volatility regimes.
# -----------------------------------------------------------------------------
vol_target_size <- function(
    portfolio_value,
    current_price,
    annual_vol,          # annualised volatility of the stock (e.g. 0.30 = 30%)
    target_daily_vol = 0.01,   # 1% of portfolio value risked per day
    max_position_pct = 0.05    # hard cap: never more than 5% of portfolio
) {
  if (is.na(annual_vol) || annual_vol <= 0 || current_price <= 0) return(0)

  daily_vol      <- annual_vol / sqrt(252)
  dollar_risk    <- portfolio_value * target_daily_vol
  shares_raw     <- floor(dollar_risk / (current_price * daily_vol))

  # Apply hard position cap
  max_shares_cap <- floor((portfolio_value * max_position_pct) / current_price)
  shares         <- min(shares_raw, max_shares_cap)

  list(
    shares             = max(0, shares),
    dollar_exposure    = max(0, shares) * current_price,
    pct_of_portfolio   = (max(0, shares) * current_price) / portfolio_value,
    annual_vol_used    = annual_vol,
    daily_vol_used     = daily_vol,
    method             = "Volatility-Targeted"
  )
}

# -----------------------------------------------------------------------------
# compute_position_size()
# Master sizing function — combines Kelly + Vol-Target, takes the MINIMUM
# of the two recommendations for conservative sizing.
# Returns a full recommendation with rationale.
# -----------------------------------------------------------------------------
compute_position_size <- function(
    symbol_xts,
    portfolio_value,
    backtest_stats = NULL,
    target_daily_vol = 0.01,
    max_position_pct = 0.05
) {
  if (is.null(symbol_xts) || nrow(symbol_xts) < 30) {
    return(list(error = "Insufficient price data"))
  }

  current_price <- as.numeric(tail(Cl(symbol_xts), 1))
  returns       <- as.numeric(na.omit(ROC(Cl(symbol_xts), n = 1)))
  annual_vol    <- sd(returns, na.rm = TRUE) * sqrt(252)

  # Vol-target sizing
  vol_rec <- vol_target_size(
    portfolio_value  = portfolio_value,
    current_price    = current_price,
    annual_vol       = annual_vol,
    target_daily_vol = target_daily_vol,
    max_position_pct = max_position_pct
  )

  # Kelly sizing (only if backtest stats available)
  kelly_rec <- if (!is.null(backtest_stats) &&
                   !is.null(backtest_stats$win_rate) &&
                   !is.null(backtest_stats$avg_win_pct) &&
                   !is.null(backtest_stats$avg_loss_pct)) {

    k_frac  <- kelly_size(backtest_stats$win_rate,
                          backtest_stats$avg_win_pct,
                          backtest_stats$avg_loss_pct)
    k_shares <- floor((portfolio_value * k_frac) / current_price)
    list(
      fraction         = k_frac,
      shares           = max(0, k_shares),
      dollar_exposure  = max(0, k_shares) * current_price,
      pct_of_portfolio = k_frac
    )
  } else NULL

  # Take conservative minimum
  final_shares <- if (!is.null(kelly_rec)) {
    min(vol_rec$shares, kelly_rec$shares)
  } else {
    vol_rec$shares
  }

  list(
    current_price      = round(current_price, 2),
    annual_vol         = round(annual_vol, 4),
    recommended_shares = final_shares,
    dollar_exposure    = round(final_shares * current_price, 2),
    pct_of_portfolio   = round((final_shares * current_price) / portfolio_value, 4),
    vol_target_shares  = vol_rec$shares,
    kelly_shares       = if (!is.null(kelly_rec)) kelly_rec$shares else NA,
    kelly_fraction     = if (!is.null(kelly_rec)) round(kelly_rec$fraction, 4) else NA,
    method             = if (!is.null(kelly_rec)) "Min(Vol-Target, Half-Kelly)" else "Vol-Target only"
  )
}
