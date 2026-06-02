# =============================================================================
# R/backtest_engine.R
# Vectorized walk-forward backtesting engine
# =============================================================================

library(TTR)
library(quantmod)
library(dplyr)
library(purrr)
library(tibble)
library(lubridate)

# -----------------------------------------------------------------------------
# run_backtest()
# Runs a full backtest on a single symbol's XTS data.
# Returns a list: trades (tibble) + performance stats (list)
# -----------------------------------------------------------------------------
run_backtest <- function(
    symbol_xts,
    symbol_name      = "UNKNOWN",
    entry_z          = -2.0,
    stop_loss_pct    = 0.05,
    take_profit_pct  = 0.15,
    max_hold_days    = 20,
    roc_lag          = 1,
    rolling_window   = 252,
    initial_capital  = 10000
) {

  if (is.null(symbol_xts) || nrow(symbol_xts) < (rolling_window + roc_lag + 10)) {
    return(list(trades = tibble(), stats = list(error = "Insufficient data")))
  }

  # --- Compute rolling z-score (same algo as outlier-detector.R) -------------
  roc_data  <- ROC(Cl(symbol_xts), n = roc_lag)
  roll_mean <- rollapply(roc_data, width = rolling_window, FUN = mean,
                         na.rm = TRUE, fill = NA, align = "right")
  roll_sd   <- rollapply(roc_data, width = rolling_window, FUN = sd,
                         na.rm = TRUE, fill = NA, align = "right")
  roc_z     <- (roc_data - roll_mean) / roll_sd

  prices    <- as.numeric(Cl(symbol_xts))
  dates     <- index(symbol_xts)
  z_scores  <- as.numeric(roc_z)

  # --- Find entry signals (z-score dips) ------------------------------------
  entry_idx <- which(z_scores <= entry_z)
  entry_idx <- entry_idx[!is.na(entry_idx)]

  if (length(entry_idx) == 0) {
    return(list(
      trades = tibble(),
      stats  = list(
        n_trades = 0, total_return = 0, sharpe = NA,
        sortino = NA, max_drawdown = 0, win_rate = NA,
        profit_factor = NA, calmar = NA, avg_hold_days = NA,
        symbol = symbol_name
      )
    ))
  }

  # --- Simulate each trade ---------------------------------------------------
  trades <- map_dfr(entry_idx, function(i) {
    if (i >= length(prices)) return(NULL)

    entry_price  <- prices[i]
    entry_date   <- dates[i]
    stop_price   <- entry_price * (1 - stop_loss_pct)
    target_price <- entry_price * (1 + take_profit_pct)

    # Look forward up to max_hold_days
    end_idx     <- min(i + max_hold_days, length(prices))
    future_idx  <- (i + 1):end_idx
    future_px   <- prices[future_idx]
    future_dt   <- dates[future_idx]

    if (length(future_px) == 0) return(NULL)

    # First bar that hits stop or target
    hit_stop   <- which(future_px <= stop_price)[1]
    hit_target <- which(future_px >= target_price)[1]

    exit_idx_local <- dplyr::coalesce(
      if (!is.na(hit_stop)   && !is.na(hit_target)) as.integer(min(hit_stop, hit_target))
      else if (!is.na(hit_stop))   as.integer(hit_stop)
      else if (!is.na(hit_target)) as.integer(hit_target)
      else NA_integer_,
      as.integer(length(future_px))  # time exit
    )

    exit_price <- future_px[exit_idx_local]
    exit_date  <- future_dt[exit_idx_local]
    hold_days  <- as.numeric(exit_date - entry_date)
    pnl_pct    <- (exit_price - entry_price) / entry_price
    exit_type  <- if (!is.na(hit_stop)   && exit_idx_local == hit_stop)   "Stop"
                  else if (!is.na(hit_target) && exit_idx_local == hit_target) "Target"
                  else "Time"

    tibble(
      symbol      = symbol_name,
      entry_date  = entry_date,
      exit_date   = exit_date,
      entry_price = round(entry_price, 2),
      exit_price  = round(exit_price,  2),
      pnl_pct     = round(pnl_pct, 4),
      pnl_dollar  = round(pnl_pct * initial_capital, 2),
      hold_days   = hold_days,
      exit_type   = exit_type,
      entry_z     = round(z_scores[i], 2)
    )
  })

  if (nrow(trades) == 0) {
    return(list(trades = tibble(), stats = list(n_trades = 0, symbol = symbol_name)))
  }

  # --- Performance statistics -----------------------------------------------
  stats <- compute_performance_stats(trades, initial_capital, symbol_name)

  list(trades = trades, stats = stats)
}

# -----------------------------------------------------------------------------
# compute_performance_stats()
# Computes all hedge-fund standard metrics from a trades tibble
# -----------------------------------------------------------------------------
compute_performance_stats <- function(trades, initial_capital = 10000, symbol = "") {

  if (nrow(trades) == 0) return(list(n_trades = 0, symbol = symbol))

  r          <- trades$pnl_pct
  winners    <- r[r > 0]
  losers     <- r[r < 0]

  # Equity curve (compounded)
  equity     <- initial_capital * cumprod(1 + r)
  peak       <- cummax(equity)
  drawdowns  <- (equity - peak) / peak
  max_dd     <- min(drawdowns)

  total_return   <- prod(1 + r) - 1
  n_trades       <- nrow(trades)
  win_rate       <- if (n_trades > 0) mean(r > 0) else NA
  avg_win        <- if (length(winners) > 0) mean(winners) else 0
  avg_loss       <- if (length(losers)  > 0) abs(mean(losers)) else 0
  profit_factor  <- if (avg_loss > 0) (sum(winners) / abs(sum(losers))) else NA

  # Annualised metrics (assume 252 trading days)
  avg_hold       <- mean(trades$hold_days, na.rm = TRUE)
  trades_per_yr  <- 252 / max(avg_hold, 1)
  ann_return     <- (1 + total_return)^(trades_per_yr / n_trades) - 1

  sharpe  <- if (sd(r) > 0) (mean(r) / sd(r)) * sqrt(252 / max(avg_hold, 1)) else NA
  sortino <- if (length(losers) > 0 && sd(losers) > 0) {
    (mean(r) / sd(losers)) * sqrt(252 / max(avg_hold, 1))
  } else NA
  calmar  <- if (max_dd < 0) ann_return / abs(max_dd) else NA

  list(
    symbol         = symbol,
    n_trades       = n_trades,
    total_return   = round(total_return,  4),
    ann_return     = round(ann_return,    4),
    sharpe         = round(sharpe,        2),
    sortino        = round(sortino,       2),
    calmar         = round(calmar,        2),
    max_drawdown   = round(max_dd,        4),
    win_rate       = round(win_rate,      4),
    profit_factor  = round(profit_factor, 2),
    avg_hold_days  = round(avg_hold,      1),
    avg_win_pct    = round(avg_win,       4),
    avg_loss_pct   = round(avg_loss,      4),
    equity_curve   = equity
  )
}

# -----------------------------------------------------------------------------
# walk_forward_backtest()
# Splits data into rolling train/test windows, runs backtest on each.
# Prevents look-ahead bias and overfitting on a single in-sample period.
# train_years: how many years of history used to calibrate
# test_years:  how many years evaluated out-of-sample
# -----------------------------------------------------------------------------
walk_forward_backtest <- function(
    symbol_xts,
    symbol_name     = "UNKNOWN",
    train_years     = 2,
    test_years      = 1,
    entry_z         = -2.0,
    stop_loss_pct   = 0.05,
    take_profit_pct = 0.15,
    max_hold_days   = 20
) {

  dates      <- index(symbol_xts)
  start_year <- year(min(dates))
  end_year   <- year(max(dates))

  all_trades <- list()
  fold       <- 1

  test_start_year <- start_year + train_years
  while ((test_start_year + test_years - 1) <= end_year) {

    train_start <- as.Date(paste0(test_start_year - train_years, "-01-01"))
    train_end   <- as.Date(paste0(test_start_year - 1, "-12-31"))
    test_start  <- as.Date(paste0(test_start_year, "-01-01"))
    test_end    <- as.Date(paste0(test_start_year + test_years - 1, "-12-31"))

    train_xts <- symbol_xts[paste0(train_start, "/", train_end)]
    test_xts  <- symbol_xts[paste0(test_start,  "/", test_end)]

    if (nrow(train_xts) < 100 || nrow(test_xts) < 20) {
      test_start_year <- test_start_year + test_years
      next
    }

    # Run on OUT-OF-SAMPLE test window only
    result <- run_backtest(
      symbol_xts      = test_xts,
      symbol_name     = symbol_name,
      entry_z         = entry_z,
      stop_loss_pct   = stop_loss_pct,
      take_profit_pct = take_profit_pct,
      max_hold_days   = max_hold_days
    )

    if (nrow(result$trades) > 0) {
      result$trades$fold       <- fold
      result$trades$fold_label <- paste0(year(test_start), "-", year(test_end))
      all_trades[[fold]]       <- result$trades
    }

    fold            <- fold + 1
    test_start_year <- test_start_year + test_years
  }

  combined <- bind_rows(all_trades)
  if (nrow(combined) == 0) return(list(trades = tibble(), stats = list()))

  stats <- compute_performance_stats(combined, symbol = paste(symbol_name, "[Walk-Forward]"))
  list(trades = combined, stats = stats)
}

# -----------------------------------------------------------------------------
# monte_carlo_backtest()
# Bootstrap-resamples the trades n_sims times to produce confidence bands
# on final equity, Sharpe, and max drawdown.
# -----------------------------------------------------------------------------
monte_carlo_backtest <- function(trades, initial_capital = 10000, n_sims = 1000) {

  if (nrow(trades) == 0) return(NULL)

  r          <- trades$pnl_pct
  n_trades   <- length(r)

  sim_results <- map_dfr(seq_len(n_sims), function(s) {
    sampled_r <- sample(r, size = n_trades, replace = TRUE)
    equity    <- initial_capital * cumprod(1 + sampled_r)
    peak      <- cummax(equity)
    drawdowns <- (equity - peak) / peak

    tibble(
      sim          = s,
      final_equity = tail(equity, 1),
      max_drawdown = min(drawdowns),
      total_return = tail(equity, 1) / initial_capital - 1,
      sharpe       = if (sd(sampled_r) > 0) mean(sampled_r) / sd(sampled_r) * sqrt(252) else NA_real_
    )
  })

  list(
    sim_results    = sim_results,
    median_return  = median(sim_results$total_return),
    p05_return     = quantile(sim_results$total_return, 0.05),
    p95_return     = quantile(sim_results$total_return, 0.95),
    median_sharpe  = median(sim_results$sharpe, na.rm = TRUE),
    median_max_dd  = median(sim_results$max_drawdown),
    prob_profit    = mean(sim_results$total_return > 0)
  )
}

# -----------------------------------------------------------------------------
# parameter_sweep()
# Grid search over entry_z x stop_loss x take_profit combinations.
# Returns ranked tibble — lets you find the robust parameter region.
# -----------------------------------------------------------------------------
parameter_sweep <- function(
    symbol_xts,
    symbol_name = "UNKNOWN",
    entry_z_seq         = c(-1.5, -2.0, -2.5, -3.0),
    stop_loss_seq       = c(0.03, 0.05, 0.07, 0.10),
    take_profit_seq     = c(0.08, 0.12, 0.15, 0.20),
    max_hold_days       = 20
) {

  grid <- expand.grid(
    entry_z         = entry_z_seq,
    stop_loss_pct   = stop_loss_seq,
    take_profit_pct = take_profit_seq,
    stringsAsFactors = FALSE
  )

  results <- map_dfr(seq_len(nrow(grid)), function(i) {
    p <- grid[i, ]
    r <- run_backtest(
      symbol_xts      = symbol_xts,
      symbol_name     = symbol_name,
      entry_z         = p$entry_z,
      stop_loss_pct   = p$stop_loss_pct,
      take_profit_pct = p$take_profit_pct,
      max_hold_days   = max_hold_days
    )
    s <- r$stats
    tibble(
      entry_z         = p$entry_z,
      stop_loss_pct   = p$stop_loss_pct,
      take_profit_pct = p$take_profit_pct,
      n_trades        = s$n_trades       %||% 0,
      total_return    = s$total_return   %||% NA_real_,
      sharpe          = s$sharpe         %||% NA_real_,
      sortino         = s$sortino        %||% NA_real_,
      max_drawdown    = s$max_drawdown   %||% NA_real_,
      win_rate        = s$win_rate       %||% NA_real_,
      profit_factor   = s$profit_factor  %||% NA_real_,
      calmar          = s$calmar         %||% NA_real_
    )
  })

  # Rank by Sharpe (primary), Calmar (secondary)
  results %>%
    filter(!is.na(sharpe), n_trades >= 5) %>%
    arrange(desc(sharpe), desc(calmar))
}
