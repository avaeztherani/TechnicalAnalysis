# ============================================================
# crossover.R : Crossover signals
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

# Input : arr1, arr2 (same length)
# Output: character vector: "Up", "Down" or "None"
# NA in either series at i or i-1 -> "None"

crossover <- function(arr1, arr2) {
  # Check if the length of both arrays is the same
  if (length(arr1) != length(arr2)) {
    stop("Both arrays should have the same length")
  }

  # Initialize a vector to store the crossover signals
  crossover_signals    <- character(length(arr1))
  crossover_signals[1] <- "None"

  # Check for crossovers at each data point
  for (i in seq_along(arr1)[-1]) {
    pair_now  <- c(arr1[i], arr2[i])
    pair_prev <- c(arr1[i - 1], arr2[i - 1])
    if (anyNA(c(pair_now, pair_prev))) {
      crossover_signals[i] <- "None"
    } else if (arr1[i] > arr2[i] && arr1[i - 1] <= arr2[i - 1]) {
      crossover_signals[i] <- "Up"
    } else if (arr1[i] < arr2[i] && arr1[i - 1] >= arr2[i - 1]) {
      crossover_signals[i] <- "Down"
    } else {
      crossover_signals[i] <- "None"
    }
  }

  return(crossover_signals)
}
