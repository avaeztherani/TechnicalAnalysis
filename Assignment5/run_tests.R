# ============================================================
# run_tests.R : test log for all nine indicators
# Ali Vaez Therani | BDA400 | Assignment 5
# ============================================================
# Run:   setwd("<this folder>"); source("run_tests.R")
# Output: a PASS / FAIL table, then the raw values.
# Reference values: worked by hand in Google Sheets (see
#   VaezTherani_A05_Sheets_Check.xlsx) and base R / TTR for the
#   long-series checks. TTR is used only here, never in the functions.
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

for (f in c("sma.R", "ema.R", "macd.R", "stdev.R", "linreg.R",
            "rsi.R", "stoch_rsi.R", "crossover.R", "crossunder.R")) source(f)

results <- data.frame(test = character(), status = character(), stringsAsFactors = FALSE)
check <- function(name, ok) {
  results[nrow(results) + 1, ] <<- c(name, ifelse(isTRUE(ok), "PASS", "FAIL"))
}

# ---- Reference values from the Sheets check (brief sample data) ----
d    <- c(10, 12, 15, 20, 18, 22, 25, 24, 21)
a2   <- c(18, 20, 22, 18, 15, 12, 10, 11, 13)
rdat <- c(45, 50, 48, 55, 52, 49, 58, 60, 65, 62)

check("sma   period 3 (7 values)",
      isTRUE(all.equal(sma(d, 3), c(37, 47, 53, 60, 65, 71, 70) / 3)))
check("ema   period 3, last value 22.078125",
      isTRUE(all.equal(tail(ema(d, 3), 1), 22.078125)))
check("stdev population = 4.9466",
      abs(stdev(d) - 4.946629) < 1e-6)
check("macd  histogram first value = 0",
      macd(c(100, 105, 110, 115, 120, 125, 130), 3, 5, 2)$histogram[1] == 0)
check("linreg(d, 5, 0) slope = 26/35",
      isTRUE(all.equal(linreg(d, 5, 0)$slope, 26 / 35)))
check("rsi   period 5, day 6 = 50.5263",
      abs(rsi(rdat, 5)[6] - 50.52632) < 1e-4)
check("crossover  Up at position 4 only",
      identical(which(crossover(d, a2) == "Up"), 4L))
check("crossunder (a2 under d) True at 4",
      identical(which(crossunder(a2, d) == "True"), 4L))

# ---- Error handling ----
check("sma   stops when data shorter than period",
      inherits(try(sma(1:2, 5), silent = TRUE), "try-error"))
check("linreg stops when offset >= length",
      inherits(try(linreg(1:10, 4, 4), silent = TRUE), "try-error"))
check("crossover stops on unequal lengths",
      inherits(try(crossover(1:3, 1:5), silent = TRUE), "try-error"))
check("stoch_rsi stops when period > data (brief example)",
      inherits(try(stoch_rsi(rdat, 14, 3, 3), silent = TRUE), "try-error"))

# ---- Long series cross-check (TTR sample prices 'ttrc', 500 days) ----
suppressMessages(library(TTR)); data(ttrc)
cl <- ttrc$Close[1:500]
check("sma(20) == TTR::SMA",  isTRUE(all.equal(sma(cl, 20), as.numeric(na.omit(SMA(cl, 20))))))
check("stdev == sd * sqrt((n-1)/n)", isTRUE(all.equal(stdev(cl), sd(cl) * sqrt(499 / 500))))
lr <- linreg(cl, 30, 0); seg <- cl[470:500]
check("linreg(30,0) == lm() on 31 points",
      isTRUE(all.equal(unname(coef(lm(seg ~ seq_along(seg)))), c(lr$intercept, lr$slope))))
check("rsi(14) meets TTR::RSI by day 500",
      abs(rsi(cl, 14)[500] - as.numeric(RSI(cl, 14))[500]) < 1e-6)
sr <- stoch_rsi(cl, 14, 3, 3)
check("stoch_rsi %K inside [0, 1]", all(sr$k_line >= 0 & sr$k_line <= 1, na.rm = TRUE))

cat("TEST SUMMARY\n")
print(results, row.names = FALSE)
cat(sprintf("\n%d of %d passed\n", sum(results$status == "PASS"), nrow(results)))

cat("\nRAW VALUES (brief sample data)\n")
cat("sma(d,3)      :", round(sma(d, 3), 4), "\n")
cat("ema(d,3)      :", round(ema(d, 3), 4), "\n")
m <- macd(c(100, 105, 110, 115, 120, 125, 130), 3, 5, 2)
cat("macd line     :", round(m$macd_line, 4), "\n")
cat("signal line   :", round(m$signal_line, 4), "\n")
cat("histogram     :", round(m$histogram, 4), "\n")
cat("stdev(d)      :", round(stdev(d), 4), "\n")
l <- linreg(d, 5, 0)
cat("linreg slope  :", round(l$slope, 4), " intercept:", round(l$intercept, 4), "\n")
cat("rsi(rdat,5)   :", round(rsi(rdat, 5), 2), "\n")
s <- stoch_rsi(rdat, 5, 3, 3)
cat("%K            :", round(s$k_line, 4), "\n")
cat("%D            :", round(s$d_line, 4), "\n")
cat("crossover     :", crossover(d, a2), "\n")
cat("crossunder    :", crossunder(d, a2), "\n")
cat("\nRSI(14) vs TTR on ttrc (gap closes as smoothing settles)\n")
r <- rsi(cl, 14); t <- as.numeric(RSI(cl, 14))
print(data.frame(day = c(15, 30, 100, 500), mine = round(r[c(15, 30, 100, 500)], 4),
                 ttr = round(t[c(15, 30, 100, 500)], 4)), row.names = FALSE)
