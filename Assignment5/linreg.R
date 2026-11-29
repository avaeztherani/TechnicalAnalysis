# ============================================================
# linreg.R : Linear Regression (least squares)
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

# Input : regressionSource, regressionLength, regressionOffset
# Output: list(slope, intercept, predicted_values)
# Window: start = max(1, n - length + offset), end = min(n, n - offset)
#         Copied from the pseudocode. Offset 0 gives length + 1 points.

linreg <- function(regressionSource, regressionLength, regressionOffset) {
  # Calculate the total number of elements in the regressionSource
  n <- length(regressionSource)

  # Check if regressionLength is greater than the number of elements in regressionSource
  if (regressionLength > n) {
    stop("regressionLength cannot be greater than the number of elements in regressionSource")
  }

  # Check if regressionOffset is greater than or equal to regressionLength
  if (regressionOffset >= regressionLength) {
    stop("regressionOffset must be less than regressionLength")
  }

  # Calculate the starting index for the regressionSource
  start_index <- max(1, n - regressionLength + regressionOffset)

  # Calculate the ending index for the regressionSource
  end_index <- min(n, n - regressionOffset)

  # Extract the relevant portion of regressionSource
  source_subset <- regressionSource[start_index:end_index]

  # Calculate the index values for the regression points
  index_values <- 1:length(source_subset)

  # Calculate the sum of index values and the sum of source_subset
  sum_index  <- sum(index_values)
  sum_source <- sum(source_subset)

  # Calculate the mean of index values and the mean of source_subset
  mean_index  <- sum_index / length(index_values)
  mean_source <- sum_source / length(source_subset)

  # Calculate the numerator and denominator for the linear regression formula
  numerator   <- sum((index_values - mean_index) * (source_subset - mean_source))
  denominator <- sum((index_values - mean_index)^2)

  # Calculate the slope and intercept of the linear regression line
  slope     <- numerator / denominator
  intercept <- mean_source - slope * mean_index

  # Calculate the predicted values for the regressionSource
  predicted_values <- slope * index_values + intercept

  # Return the slope, intercept, and predicted values as a list
  result <- list(
    slope            = slope,
    intercept        = intercept,
    predicted_values = predicted_values
  )
  return(result)
}
