# ============================================================
# VaezTherani_BDA400_A02_display.R
# BDA400 | Assignment 2 | Display utilities and visualisation
# Ali Vaez Therani
# ============================================================
# AI Assistance Declaration: I used ChatGPT (free tier) for formatting ideas.
# Prompts used: "What fields does a Yahoo Finance quote summary show?",
# "Format numbers with sprintf in R with thousands separators". I verified
# outputs using Google Sheets, an independent cross-check in R, and a self
# spot-check against Yahoo Finance. All final calculations are done by
# myself. I am responsible for the accuracy and originality of this work.
# ============================================================
# Display formats implemented:
#   A. Quote card   (Yahoo-style summary for the latest day)
#   B. History view (last 10 rows)
#   C. Statistics table (all symbols)
#   D. Charts       (candlestick with volume, close with MA10 / MA30)
# ============================================================

source("VaezTherani_BDA400_A02_functions.R")

# ---- A. Quote card -------------------------------------------
quote_card <- function(sym, df) {
  last <- df[nrow(df), ]
  prev <- df[nrow(df) - 1, ]
  chg  <- last$Close - prev$Close
  yr   <- df[df$Date > max(df$Date) - 365, ]
  cat(sprintf("\n%-6s  %s\n", sym, format(last$Date)))
  cat(sprintf("  Close      : %10.2f   (%+.2f, %+.2f%%)\n", last$Close, chg, 100 * chg / prev$Close))
  cat(sprintf("  Day range  : %10.2f - %.2f\n", last$Low, last$High))
  cat(sprintf("  52-wk range: %10.2f - %.2f\n", min(yr$Low), max(yr$High)))
  cat(sprintf("  Volume     : %s\n", format(last$Volume, big.mark = ",")))
}

# ---- B. History view -----------------------------------------
history_view <- function(sym, df, n = 10) {
  cat("\nHistory:", sym, "(last", n, "rows)\n")
  h <- tail(df, n)
  h[2:5] <- round(h[2:5], 2)
  print(h[, c("Date", "Open", "High", "Low", "Close", "Volume")], row.names = FALSE)
}

# ---- C. Statistics table -------------------------------------
stats_view <- function(tbl) {
  cat("\nStatistics (Close)\n")
  num <- sapply(tbl, is.numeric)
  tbl[num] <- lapply(tbl[num], function(v) round(v, 2))
  print(tbl, row.names = FALSE)
}

# ---- D. Charts -----------------------------------------------
chart_views <- function(sym, df, ma) {
  x <- xts::xts(df[, c("Open", "High", "Low", "Close", "Volume")], order.by = df$Date)
  png(paste0(sym, "_candles.png"), width = 1000, height = 600)
  chartSeries(x, name = paste(sym, "daily candles"), theme = chartTheme("white"),
              TA = "addVo();addSMA(n = 10, col = 'blue');addSMA(n = 30, col = 'red')")
  invisible(dev.off())

  png(paste0(sym, "_close_ma.png"), width = 1000, height = 450)
  plot(ma$Date, ma$Close, type = "l", col = "grey30", xlab = "", ylab = "USD",
       main = paste(sym, "| Close, MA10, MA30"))
  lines(ma$Date, ma$MA_short, col = "#1565C0", lwd = 2)
  lines(ma$Date, ma$MA_long, col = "#C62828", lwd = 2)
  legend("topleft", c("Close", "MA10", "MA30"), col = c("grey30", "#1565C0", "#C62828"),
         lwd = c(1, 2, 2), bty = "n")
  invisible(dev.off())
}

# ---- Run -----------------------------------------------------
if (sys.nframe() == 0 || interactive()) {
  stocks <- load_stock_data()
  if (length(attr(stocks, "failed"))) cat("Failed:", attr(stocks, "failed"), "\n")
  st <- build_stats_table(stocks)
  for (s in names(stocks)) {
    quote_card(s, stocks[[s]])
    history_view(s, stocks[[s]])
  }
  stats_view(st$table)
  for (s in names(stocks)) chart_views(s, stocks[[s]], st$stats[[s]]$ma)
}
