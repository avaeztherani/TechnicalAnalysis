# ============================================================
# stdev.R : Standard Deviation (population, divide by n)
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

# Input : data
# Output: single number
# Note  : sd() in base R divides by n - 1. This function divides by n.

stdev <- function(data) {
  stopifnot(is.numeric(data), length(data) > 0)

  # Calculate the mean of the data
  mean_value <- sum(data) / length(data)

  # Calculate the differences between the data points and the mean
  diff_values <- numeric(length(data))
  for (i in 1:length(data)) diff_values[i] <- data[i] - mean_value

  # Calculate the squared differences
  squared_diff <- numeric(length(diff_values))
  for (i in 1:length(diff_values)) squared_diff[i] <- diff_values[i]^2

  # Calculate the variance (mean of squared differences)
  variance <- sum(squared_diff) / length(squared_diff)

  # Calculate the standard deviation (square root of the variance)
  standard_deviation <- sqrt(variance)

  return(standard_deviation)
}
