# ============================================================
# stoch_rsi.R : Stochastic RSI
# Ali Vaez Therani | BDA400 | Assignment 5
# Base R only. No indicator packages.
#
# AI Assistance Declaration: I used ChatGPT (free tier) on 22 November 2026
# to review my understanding of each formula before coding. Prompts used:
# "Explain Wilder's smoothing in RSI with a numeric example", "Why does
# TTR::EMA start with an SMA?", "How do I write a test summary table in base
# R that shows PASS or FAIL?", "What is the difference between population
# and sample standard deviation?" I verified outputs using Google Sheets
# (VaezTherani_A05_Sheets_Check.xlsx with the brief's sample data), an
# independent cross-check against TTR and lm() on 500 closing prices, and a
# self spot-check of the linreg slope as a fraction (26/35). All final
# calculations are done by myself. I am responsible for the accuracy and
# originality of this work.
# ============================================================

# Input : data, period, k_period, d_period
# Output: list(k_line, d_line)
# Depends on rsi() and sma()
# Min/max: whole RSI series (course pseudocode), NA skipped.

if (!exists("rsi")) source("rsi.R")
if (!exists("sma")) source("sma.R")

stoch_rsi <- function(data, period, k_period, d_period) {
  # Calculate the RSI
  rsi_values <- rsi(data, period)

  valid <- rsi_values[!is.na(rsi_values)]
  if (length(valid) == 0) {
    stop("RSI could not be calculated: period must be smaller than length(data)")
  }

  # Calculate the StochRSI
  min_rsi  <- min(valid)
  max_rsi  <- max(valid)
  k_values <- (rsi_values - min_rsi) / (max_rsi - min_rsi)

  # Calculate the %K line (StochRSI)
  k_line <- sma(k_values, k_period)

  # Calculate the %D line (3-day simple moving average of %K)
  d_line <- sma(k_line, d_period)

  # Return the %K and %D lines as a list
  result <- list(k_line = k_line, d_line = d_line)
  return(result)
}
