# =============================================================================
# R/risk.R
# Portfolio risk management engine
# VaR / CVaR, correlation, drawdown halt gate, rolling Sharpe
# =============================================================================

library(dplyr)
library(purrr)

# -----------------------------------------------------------------------------
# compute_var()
# Historical Value at Risk and Conditional VaR (Expected Shortfall)
# Historical simulation is more honest than parametric VaR for fat-tailed
# equity returns.
# -----------------------------------------------------------------------------
compute_var <- function(returns, portfolio_value, confidence = 0.95) {
  if (length(returns) < 20) return(list(var = NA, cvar = NA))

  r_clean    <- na.omit(returns)
  var_pct    <- quantile(r_clean, 1 - confidence, names = FALSE)
  cvar_pct   <- mean(r_clean[r_clean <= var_pct], na.rm = TRUE)

  list(
    var_pct          = round(var_pct, 4),
    cvar_pct         = round(cvar_pct, 4),
    var_dollar       = round(var_pct  * portfolio_value, 2),
    cvar_dollar      = round(cvar_pct * portfolio_value, 2),
    confidence       = confidence
  )
}

# -----------------------------------------------------------------------------
# compute_portfolio_var()
# Portfolio-level VaR across all open positions (weighted sum of returns)
# -----------------------------------------------------------------------------
compute_portfolio_var <- function(positions_list, portfolio_value, confidence = 0.95) {
  # positions_list: list of named lists with keys: symbol, weight, returns_vec
  if (length(positions_list) == 0) return(list(var_pct = NA, cvar_pct = NA))

  # Weighted portfolio returns
  portfolio_returns <- Reduce("+", map(positions_list, function(p) {
    r <- na.omit(as.numeric(p$returns_vec))
    if (length(r) == 0) return(0)
    # Align to shortest length
    r * p$weight
  }))

  compute_var(portfolio_returns, portfolio_value, confidence)
}

# -----------------------------------------------------------------------------
# rolling_sharpe()
# 90-day rolling Sharpe ratio on portfolio daily returns.
# A falling rolling Sharpe is an early warning of regime change.
# -----------------------------------------------------------------------------
rolling_sharpe <- function(daily_returns, window = 90) {
  if (length(daily_returns) < window) return(rep(NA_real_, length(daily_returns)))
  
  rollapply(
    daily_returns,
    width   = window,
    FUN     = function(x) {
      if (sd(x, na.rm = TRUE) == 0) return(NA_real_)
      mean(x, na.rm = TRUE) / sd(x, na.rm = TRUE) * sqrt(252)
    },
    fill    = NA,
    align   = "right"
  )
}

# -----------------------------------------------------------------------------
# compute_drawdown()
# Computes full drawdown series and maximum drawdown from an equity curve or
# a vector of cumulative returns.
# -----------------------------------------------------------------------------
compute_drawdown <- function(equity_curve) {
  if (length(equity_curve) == 0) return(list(series = numeric(0), max_dd = 0))

  peak     <- cummax(equity_curve)
  dd       <- (equity_curve - peak) / peak

  list(
    series    = dd,
    max_dd    = min(dd, na.rm = TRUE),
    current   = tail(dd, 1)
  )
}

# -----------------------------------------------------------------------------
# check_halt_gate()
# Checks whether a daily-loss circuit breaker should halt new entries.
# Rule: if portfolio is down more than halt_threshold today, return FALSE
# (no new positions). Resets next trading day.
# -----------------------------------------------------------------------------
check_halt_gate <- function(
    current_portfolio_value,
    open_of_day_value,
    halt_threshold = 0.02    # 2% daily loss triggers halt
) {
  if (is.na(open_of_day_value) || open_of_day_value <= 0) return(TRUE)  # allow if unknown

  daily_loss_pct <- (current_portfolio_value - open_of_day_value) / open_of_day_value

  list(
    allow_new_entries = daily_loss_pct > -halt_threshold,
    daily_pnl_pct     = round(daily_loss_pct, 4),
    halted            = daily_loss_pct <= -halt_threshold,
    threshold         = halt_threshold
  )
}

# -----------------------------------------------------------------------------
# compute_correlation_matrix()
# Computes pairwise return correlations for all open positions.
# Flags pairs with |rho| > high_corr_threshold as over-concentrated.
# -----------------------------------------------------------------------------
compute_correlation_matrix <- function(returns_matrix, high_corr_threshold = 0.7) {
  if (is.null(returns_matrix) || ncol(returns_matrix) < 2) {
    return(list(matrix = NULL, high_corr_pairs = tibble()))
  }

  clean  <- na.omit(returns_matrix)
  if (nrow(clean) < 10) return(list(matrix = NULL, high_corr_pairs = tibble()))

  cor_mat <- cor(clean, use = "pairwise.complete.obs")

  # Find high-correlation pairs (upper triangle only, exclude diagonal)
  pairs <- which(abs(cor_mat) > high_corr_threshold & cor_mat < 1, arr.ind = TRUE)
  pairs <- pairs[pairs[, 1] < pairs[, 2], , drop = FALSE]  # upper triangle

  high_corr_pairs <- if (nrow(pairs) > 0) {
    tibble(
      symbol_a    = rownames(cor_mat)[pairs[, 1]],
      symbol_b    = colnames(cor_mat)[pairs[, 2]],
      correlation = round(cor_mat[pairs], 3)
    ) %>% arrange(desc(abs(correlation)))
  } else {
    tibble(symbol_a = character(), symbol_b = character(), correlation = numeric())
  }

  list(matrix = cor_mat, high_corr_pairs = high_corr_pairs)
}

# -----------------------------------------------------------------------------
# sector_exposure()
# Checks whether any GICS sector exceeds max_sector_pct of total portfolio.
# sector_map: named character vector: names = symbols, values = sector names
# weights: named numeric vector: names = symbols, values = portfolio weight
# -----------------------------------------------------------------------------
sector_exposure <- function(weights, sector_map, max_sector_pct = 0.20) {
  if (length(weights) == 0) return(tibble())

  syms <- names(weights)
  sectors <- sector_map[syms]

  tibble(symbol = syms, weight = weights, sector = sectors) %>%
    group_by(sector) %>%
    summarise(total_weight = sum(weight, na.rm = TRUE), n_stocks = n(), .groups = "drop") %>%
    mutate(
      breaches_limit = total_weight > max_sector_pct,
      limit          = max_sector_pct
    ) %>%
    arrange(desc(total_weight))
}
