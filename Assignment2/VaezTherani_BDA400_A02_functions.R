# ============================================================
# VaezTherani_BDA400_A02_functions.R
# BDA400 | Assignment 2 | Technical Analysis using R, Preliminary Stage
# Ali Vaez Therani
# ============================================================
# AI Assistance Declaration: I used ChatGPT (free tier) for ideation and
# syntax checks. Prompts used: "Write load_stock_data() in R that reads
# symbols from portfolio.txt and returns a list of data frames using
# quantmod", "Add error handling so a failed symbol is skipped", "Compute
# mode for a price vector in base R". I verified outputs using Google Sheets
# (statistics for SBUX recalculated from the exported CSV), an independent
# cross-check with summary(), sd() and TTR::SMA in R, and a self spot-check
# of three dates against Yahoo Finance. All final calculations are done by
# myself. I am responsible for the accuracy and originality of this work.
# ============================================================
# Contents
#   1. Configuration
#   2. load_stock_data()
#   3. compute_mode(), calculate_statistics()
#   4. build_stats_table()
# ============================================================

library(quantmod)
library(TTR)

# ---- 1. Configuration ----------------------------------------
config <- list(
  portfolio_file = "portfolio.txt",
  from           = "2024-01-01",
  to             = "2025-10-31",
  ma_short       = 10,
  ma_long        = 30
)

# ---- 2. load_stock_data() ------------------------------------
# Input : path to portfolio.txt, date range
# Output: named list of data frames (Date, Open, High, Low, Close, Volume, Adjusted)
# Failed symbols: logged in attr(result, "failed")
load_stock_data <- function(portfolio_file = config$portfolio_file,
                            from = config$from, to = config$to) {
  if (!file.exists(portfolio_file)) stop("Portfolio file missing: ", portfolio_file)

  symbols <- toupper(trimws(readLines(portfolio_file, warn = FALSE)))
  symbols <- symbols[symbols != ""]

  result <- list()
  failed <- character(0)

  for (sym in symbols) {
    raw <- tryCatch(
      getSymbols(sym, src = "yahoo", from = from, to = to, auto.assign = FALSE),
      error = function(e) NULL
    )
    if (is.null(raw)) {
      failed <- c(failed, sym)
      next
    }
    frame <- data.frame(Date = as.Date(index(raw)), coredata(raw), row.names = NULL)
    names(frame) <- c("Date", "Open", "High", "Low", "Close", "Volume", "Adjusted")
    result[[sym]] <- frame
  }

  attr(result, "failed") <- failed
  result
}

# ---- 3. Statistics --------------------------------------------
# compute_mode(): rounds to 0.50 USD steps before counting.
# Reason: raw prices are unique to the cent, so a plain frequency
# count returns an arbitrary value.
compute_mode <- function(x, step = 0.5) {
  binned <- round(x[!is.na(x)] / step) * step
  freq   <- table(binned)
  as.numeric(names(freq)[which.max(freq)])
}

# calculate_statistics()
# Input : one stock data frame
# Output: list(summary = 1-row data frame, ma = data frame of MA series)
calculate_statistics <- function(stock_df,
                                 ma_short = config$ma_short,
                                 ma_long  = config$ma_long) {
  cl <- stock_df$Close
  ma_s <- as.numeric(SMA(cl, n = ma_short))
  ma_l <- as.numeric(SMA(cl, n = ma_long))

  summary_row <- data.frame(
    N        = length(cl),
    Mean     = mean(cl),
    Median   = median(cl),
    Mode     = compute_mode(cl),
    SD       = sd(cl),
    MA_short = tail(ma_s, 1),
    MA_long  = tail(ma_l, 1),
    Trend    = ifelse(tail(ma_s, 1) > tail(ma_l, 1), "Short MA above long MA", "Short MA below long MA")
  )
  list(summary = summary_row,
       ma = data.frame(Date = stock_df$Date, Close = cl, MA_short = ma_s, MA_long = ma_l))
}

# ---- 4. build_stats_table() ------------------------------------
build_stats_table <- function(stock_list) {
  stats <- lapply(stock_list, calculate_statistics)
  out <- do.call(rbind, Map(function(s, x) cbind(Symbol = s, x$summary), names(stats), stats))
  rownames(out) <- NULL
  list(table = out, stats = stats)
}
