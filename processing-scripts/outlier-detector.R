# outlier-detector.R
# Detects statistically significant dips (z-score outliers) across the
# pre-loaded stock_data_list, then saves the result to all_dips_data.csv.
#
# Key algorithmic improvements over original:
#   1. Rolling 252-day window for mean/SD (vs global stats)
#      => correctly captures the current volatility regime
#   2. ROC lag and date-start are named constants, not magic numbers
#   3. require() calls moved out of the per-stock loop function
#   4. Incremental batch saves so a crash does not lose all progress

library(dygraphs)
library(tidyverse)
library(TTR)
library(quantmod)
library(lubridate)
library(zoo)

# ---- Constants (change here, not buried in function bodies) ----------------
ROC_LAG        <- 1          # daily return (n=1). Set to 5 for weekly, 21 monthly
ROLLING_WINDOW <- 252        # trading days used for rolling mean/SD (~1 year)
OUTLIER_Z      <- -2         # z-score threshold for flagging a dip
DATE_START     <- as.Date("2023-01-01")   # earliest date to include in output
BATCH_SIZE     <- 50         # stocks per incremental save (crash protection)

# ---- Core dip-detection function -------------------------------------------
#
# Uses a ROLLING z-score window so the mean and SD adapt to the current
# volatility regime rather than being diluted by distant history.
#
get_dips <- function(symbol_name) {
  tryCatch({
    data <- stock_data_list[[symbol_name]]
    if (is.null(data) || nrow(data) < (ROLLING_WINDOW + ROC_LAG + 5)) return(NULL)

    # 1. Rate of Change (daily % return by default)
    roc_data <- ROC(Cl(data), n = ROC_LAG)

    # 2. Rolling Z-score  <-- KEY FIX: was global mean/SD, now rolling window
    roll_mean <- rollapply(roc_data, width = ROLLING_WINDOW,
                           FUN = mean, na.rm = TRUE, fill = NA, align = "right")
    roll_sd   <- rollapply(roc_data, width = ROLLING_WINDOW,
                           FUN = sd,   na.rm = TRUE, fill = NA, align = "right")

    roc_z <- (roc_data - roll_mean) / roll_sd

    # 3. Merge z-score back onto OHLCV data
    this_data <- merge(data, roc_z)
    colnames(this_data)[ncol(this_data)] <- "roc_z"

    # 4. Flag outliers
    this_data$outlier <- ifelse(this_data$roc_z <= OUTLIER_Z, 1, 0)

    # 5. Convert to data frame, filter to flagged dips after DATE_START
    this_data_df <-
      this_data %>%
      as.data.frame() %>%
      rownames_to_column("date") %>%
      mutate(
        date  = as.Date(date),
        stock = symbol_name
      ) %>%
      filter(outlier == 1, date >= DATE_START) %>%
      arrange(desc(date))

    # Normalise column names (strip ticker prefix, e.g. "AAPL.Close" -> "close")
    names(this_data_df) <- tolower(sub(".*\\.", "", colnames(this_data_df)))

    gc()
    return(this_data_df)

  }, error = function(e) {
    message("[get_dips] Error processing ", symbol_name, ": ", e$message)
    return(NULL)
  })
}

# ---- Batch processing with incremental saves (crash protection) -------------

tick_names  <- names(stock_data_list)
n_stocks    <- length(tick_names)
batch_index <- split(seq_len(n_stocks), ceiling(seq_len(n_stocks) / BATCH_SIZE))

cache_dir <- "data/cache"
dir.create(cache_dir, showWarnings = FALSE, recursive = TRUE)

for (b in seq_along(batch_index)) {
  idx          <- batch_index[[b]]
  batch_tickers <- tick_names[idx]
  batch_file   <- file.path(cache_dir, sprintf("batch_%03d.rds", b))

  if (file.exists(batch_file)) {
    message(sprintf("Batch %d already cached – skipping.", b))
    next
  }

  batch_result <- purrr::map(batch_tickers, get_dips, .progress = TRUE)
  saveRDS(batch_result, file = batch_file)
  message(sprintf("Batch %d / %d saved.", b, length(batch_index)))
}

# Merge all cached batches
all_batch_files <- sort(list.files(cache_dir, pattern = "^batch_.*\.rds$", full.names = TRUE))
all_dips_data   <- do.call(rbind, unlist(lapply(all_batch_files, readRDS), recursive = FALSE))

# ---- Quick preview ---------------------------------------------------------
library(gt)
library(gtExtras)
all_dips_data %>%
  gt() %>%
  cols_hide(outlier) %>%
  fmt_number(roc_z, decimals = 2) %>%
  fmt_currency(columns = c(2:7), currency = "USD", decimals = 2) %>%
  fmt_number(volume, decimals = 0) %>%
  opt_interactive(use_filters = TRUE)
