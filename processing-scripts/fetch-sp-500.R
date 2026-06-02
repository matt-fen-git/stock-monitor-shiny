# fetch-sp-500.R
# Downloads OHLCV data for all S&P 500 constituents from Yahoo Finance.
#
# Key improvements over original:
#   1. Uses tidyquant::tq_index() instead of fragile Wikipedia XPath scraping
#   2. Removes Sys.sleep() from inside parallel workers (it only wasted wall
#      time without actually rate-limiting burst requests)
#   3. Adds incremental per-batch saves so a partial run is not lost on crash

library(tidyverse)
library(quantmod)
library(tidyquant)   # provides tq_index() - stable S&P 500 constituent list
library(future)
library(furrr)

# ---- Constants -------------------------------------------------------------
BATCH_SIZE  <- 50
cache_dir   <- "~/stock-data-cache"
output_file <- "app-files/data/stock_data_list.rds"
dir.create(cache_dir, showWarnings = FALSE, recursive = TRUE)

# ---- 1. Get S&P 500 constituent list (stable source) ----------------------
# tq_index() pulls from a maintained data source, not a scraped Wikipedia page.
sp500_table <- tq_index("SP500")
tickers        <- str_replace(sp500_table$symbol, "\\.", "-")
security_names <- sp500_table$company

cat(sprintf("Found %d S&P 500 constituents.\n", length(tickers)))

# ---- 2. Download function (no sleep — rate-limiting handled at batch level) -
download_stock_data <- function(ticker, security_name) {
  tryCatch({
    stock_xts <- getSymbols(ticker, src = "yahoo", auto.assign = FALSE)

    stock_tibble <- as_tibble(stock_xts, rownames = "Date") %>%
      mutate(
        Date     = as.Date(Date),
        Symbol   = ticker,
        Security = security_name
      ) %>%
      select(Symbol, Security, Date, everything())

    return(stock_tibble)

  }, error = function(e) {
    message("Error downloading ", ticker, " (", security_name, "): ", e$message)
    return(NULL)
  })
}

# ---- 3. Batch parallel download with incremental saves ---------------------
plan(multisession, workers = max(1, availableCores() - 1))

batch_index <- split(seq_along(tickers), ceiling(seq_along(tickers) / BATCH_SIZE))

for (b in seq_along(batch_index)) {
  idx           <- batch_index[[b]]
  batch_file    <- file.path(cache_dir, sprintf("batch_%03d.rds", b))

  if (file.exists(batch_file)) {
    message(sprintf("Batch %d already cached – skipping.", b))
    next
  }

  batch_result <- future_map2(
    .x = tickers[idx],
    .y = security_names[idx],
    .f = download_stock_data,
    .progress = TRUE
  )
  names(batch_result) <- tickers[idx]

  saveRDS(batch_result, file = batch_file)
  message(sprintf("Batch %d / %d saved to %s", b, length(batch_index), batch_file))

  # Brief pause BETWEEN batches (not inside workers) to respect rate limits
  Sys.sleep(2)
}

# ---- 4. Merge all batches --------------------------------------------------
all_batch_files  <- sort(list.files(cache_dir, pattern = "^batch_.*\.rds$", full.names = TRUE))
stock_data_list  <- do.call(c, lapply(all_batch_files, readRDS))
stock_data_list  <- stock_data_list[!sapply(stock_data_list, is.null)]

saveRDS(stock_data_list, file = output_file)
cat(sprintf("Done. %d stocks saved to: %s\n", length(stock_data_list), output_file))
