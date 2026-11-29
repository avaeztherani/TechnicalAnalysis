# ============================================================
# app.R
# BDA400 | Assignment 6 | Technical Analysis using R, Visualization Phase
# Ali Vaez Therani
# ============================================================
# AI Assistance Declaration: I used ChatGPT (free tier) for Shiny structure
# and ggplot2 layering. Prompts used: "Build a Shiny UI with KPI boxes on top
# and a chart below, without shinydashboard", "ggplot2 candlestick and area
# chart from an OHLC data frame", "How do I toggle ggplot layers on and off
# from a checkboxGroupInput?", "Label MACD crossover points on the price
# chart with geom_text", "Handle a getSymbols error in a Shiny reactive". I
# verified outputs using Google Sheets (MACD 12/26/9 and crossover rows for
# 60 days of one stock), an independent cross-check against TTR::MACD with
# the same EMA seeding, and a self spot-check of every annotated bar in the
# signal table. All final calculations are done by myself. I am responsible
# for the accuracy and originality of this work.
# ============================================================
# Sections (match the assignment steps)
#   STEP 1  Data collection and setup
#   STEP 2  Visualising stock data
#   STEP 3  Overlay technical indicators
#   STEP 4  Trading rules and annotations
#   UI / SERVER
# Run: shiny::runApp() in this folder.
# Offline test data: offline_sample_ttrc.csv (TTR package sample prices,
# dates re-indexed). Use "CSV upload" as the data source.
# ============================================================


# ---- STEP 1: Data collection and setup ----------------------
library(shiny)
library(ggplot2)
library(quantmod)

for (f in list.files("indicators", pattern = "\\.R$", full.names = TRUE)) source(f)

portfolio <- toupper(trimws(readLines("portfolio.txt", warn = FALSE)))
portfolio <- portfolio[nzchar(portfolio)]
BLUE <- "#1565C0"

#' Load OHLCV as xts from Yahoo or a CSV file.
load_ohlc <- function(source, symbol, csv_path, from, to) {
  x <- switch(source,
    "Yahoo Finance" = getSymbols(symbol, src = "yahoo", from = from, to = to,
                                 auto.assign = FALSE)[, 1:5],
    "CSV upload" = {
      d <- read.csv(csv_path, stringsAsFactors = FALSE)
      req_cols <- c("Date", "Open", "High", "Low", "Close", "Volume")
      if (!all(req_cols %in% names(d))) stop("CSV must contain: ", paste(req_cols, collapse = ", "))
      d <- d[!is.na(d$Close), ]
      xts::xts(d[, req_cols[-1]], order.by = as.Date(d$Date))
    })
  colnames(x) <- c("Open", "High", "Low", "Close", "Volume")
  x[paste0(from, "/", to)]
}

#' Daily / Weekly / Monthly bars as a data frame.
make_bars <- function(x, frame) {
  x <- switch(frame,
              "Daily"   = x,
              "Weekly"  = to.weekly(x, indexAt = "endof"),
              "Monthly" = to.monthly(x, indexAt = "endof"))
  colnames(x) <- c("Open", "High", "Low", "Close", "Volume")
  data.frame(Date = as.Date(index(x)), coredata(x), row.names = NULL)
}


# ---- STEP 4: Trading rule (defined before the charts use it) ----
# Rule: MACD line crosses the signal line.
#   MACD crosses ABOVE signal -> "Buy"
#   MACD crosses BELOW signal -> "Sell"
#   otherwise                 -> "Hold"
# Optional trend filter: only Buy when Close > SMA(trend_n),
#                        only Sell when Close < SMA(trend_n).
apply_rule <- function(b, fast, slow, sig, trend_filter, trend_n, ma_n) {
  n <- nrow(b)
  pad <- function(v) c(rep(NA_real_, n - length(v)), v)
  m <- macd(b$Close, fast, slow, sig)
  b$MACD   <- m$macd_line
  b$SIGNAL <- m$signal_line
  b$HIST   <- m$histogram
  b$SMA    <- if (n >= ma_n) pad(sma(b$Close, ma_n)) else NA_real_
  b$EMA    <- ema(b$Close, ma_n)
  b$RSI    <- if (n > 14) rsi(b$Close, 14) else NA_real_
  b$TREND  <- if (n >= trend_n) pad(sma(b$Close, trend_n)) else NA_real_

  cx <- crossover(b$MACD, b$SIGNAL)
  cx[seq_len(min(slow, n))] <- "None"            # EMAs still settling
  buy  <- cx == "Up"
  sell <- cx == "Down"
  if (trend_filter) {
    buy  <- buy  & !is.na(b$TREND) & b$Close > b$TREND
    sell <- sell & !is.na(b$TREND) & b$Close < b$TREND
  }
  b$Signal <- ifelse(buy, "Buy", ifelse(sell, "Sell", "Hold"))
  b
}

#' Simple long-only test of the rule: buy on Buy, sell on next Sell.
backtest <- function(b) {
  pos <- FALSE; entry <- NA; trades <- c()
  for (i in seq_len(nrow(b))) {
    if (!pos && b$Signal[i] == "Buy")  { pos <- TRUE;  entry <- b$Close[i] }
    else if (pos && b$Signal[i] == "Sell") { pos <- FALSE; trades <- c(trades, b$Close[i] / entry - 1) }
  }
  list(trades = length(trades),
       win_rate = if (length(trades)) mean(trades > 0) else NA,
       total_return = if (length(trades)) prod(1 + trades) - 1 else NA,
       open = pos)
}


# ---- STEP 2: Visualising stock data -------------------------
base_chart <- function(b, type) {
  g <- ggplot(b, aes(x = Date))
  if (type == "Area") {
    # ribbon from just below the period low, so the area does not start at 0
    floor_y <- min(b$Close) * 0.97
    g + geom_ribbon(aes(ymin = floor_y, ymax = Close), fill = "#BBDEFB", colour = BLUE, linewidth = 0.4)
  } else if (type == "Line") {
    g + geom_line(aes(y = Close), colour = BLUE, linewidth = 0.6)
  } else {
    w <- 0.4 * as.numeric(median(diff(b$Date)))
    g + geom_segment(aes(xend = Date, y = Low, yend = High), colour = "grey50") +
        geom_rect(aes(xmin = Date - w, xmax = Date + w,
                      ymin = pmin(Open, Close), ymax = pmax(Open, Close),
                      fill = Close >= Open)) +
        scale_fill_manual(values = c(`TRUE` = "#90CAF9", `FALSE` = "#455A64"), guide = "none")
  }
}


# ---- STEP 3: Overlay technical indicators ------------------
add_overlays <- function(g, b, ind) {
  if ("Moving Averages" %in% ind) {
    g <- g + geom_line(aes(y = SMA, colour = "SMA"), na.rm = TRUE, linewidth = 0.8) +
             geom_line(aes(y = EMA, colour = "EMA"), linetype = "dashed", linewidth = 0.8) +
             scale_colour_manual(values = c(SMA = "#EF6C00", EMA = "#6A1B9A"), name = NULL)
  }
  g
}

# Lower panels are drawn as separate plots so each keeps its own scale.
rsi_panel <- function(b) {
  ggplot(b, aes(Date, RSI)) + geom_line(colour = BLUE, na.rm = TRUE) +
    geom_hline(yintercept = c(30, 70), colour = c("#2E7D32", "#C62828"), linetype = "dotted") +
    coord_cartesian(ylim = c(0, 100)) + labs(x = NULL, y = "RSI(14)") + theme_light()
}
macd_panel <- function(b) {
  ggplot(b, aes(Date)) +
    geom_col(aes(y = HIST, fill = HIST > 0), show.legend = FALSE) +
    scale_fill_manual(values = c(`TRUE` = "#90CAF9", `FALSE` = "#EF9A9A")) +
    geom_line(aes(y = MACD), colour = BLUE) +
    geom_line(aes(y = SIGNAL), colour = "#EF6C00") +
    labs(x = NULL, y = "MACD") + theme_light()
}


# ---- STEP 4: Annotations ------------------------------------
add_annotations <- function(g, b) {
  s <- b[b$Signal != "Hold", ]
  if (!nrow(s)) return(g)
  off <- 0.04 * diff(range(b$Close))
  s$y <- ifelse(s$Signal == "Buy", s$Close - off, s$Close + off)
  g + geom_point(data = s, aes(y = Close), shape = 21, size = 2.6,
                 fill = ifelse(s$Signal == "Buy", "#2E7D32", "#C62828"), colour = "white") +
      geom_text(data = s, aes(y = y, label = Signal),
                colour = ifelse(s$Signal == "Buy", "#2E7D32", "#C62828"),
                size = 3.2, fontface = "bold")
}


# ---- UI ------------------------------------------------------
kpi <- function(id, label) {
  column(3, div(style = sprintf("background:#E3F2FD;border-left:5px solid %s;padding:8px 12px;margin-bottom:10px", BLUE),
                div(style = "font-size:12px;color:#455A64", label),
                div(style = "font-size:22px;font-weight:bold;color:#0D47A1", textOutput(id, inline = TRUE))))
}

ui <- fluidPage(
  tags$head(tags$style("body{font-family:Calibri,Segoe UI,sans-serif}")),
  h2("Portfolio Technical Dashboard", style = paste0("color:", BLUE)),
  p("Ali Vaez Therani | BDA400 A06 | consumer and logistics portfolio"),
  fluidRow(
    column(3, wellPanel(
      selectInput("src", "Data source", c("Yahoo Finance", "CSV upload")),
      conditionalPanel("input.src == 'Yahoo Finance'", selectInput("symbol", "Symbol", portfolio)),
      conditionalPanel("input.src == 'CSV upload'", fileInput("upload", "CSV file", accept = ".csv")),
      dateRangeInput("date_range", "Select Date Range:", start = "2024-01-01", end = Sys.Date()),
      selectInput("time_frame", "Select Time Frame:", c("Daily", "Weekly", "Monthly")),
      radioButtons("chart_type", "Chart", c("Area", "Line", "Candlestick"), inline = TRUE),
      checkboxGroupInput("technical_indicators", "Indicators",
                         c("Moving Averages", "RSI", "MACD"), selected = c("Moving Averages", "MACD")),
      numericInput("ma_n", "MA length (SMA and EMA)", 30, 5, 200),
      tags$hr(),
      strong("Rule: MACD / signal crossover"),
      fluidRow(column(4, numericInput("fast", "Fast", 12, 2, 50)),
               column(4, numericInput("slow", "Slow", 26, 5, 100)),
               column(4, numericInput("sig", "Signal", 9, 2, 50))),
      checkboxInput("trend_filter", "Trend filter (price vs SMA)", FALSE),
      numericInput("trend_n", "Trend SMA length", 100, 20, 250),
      checkboxInput("labels", "Annotate signals on chart", TRUE)
    )),
    column(9,
      fluidRow(kpi("k_close", "Last close"), kpi("k_change", "Change over period"),
               kpi("k_signals", "Buy / Sell signals"), kpi("k_bt", "Rule result (closed trades)")),
      plotOutput("stock_chart", height = "380px"),
      conditionalPanel("input.technical_indicators.indexOf('RSI') > -1", plotOutput("rsi_chart", height = "150px")),
      conditionalPanel("input.technical_indicators.indexOf('MACD') > -1", plotOutput("macd_chart", height = "170px")),
      h4("Signal log"), tableOutput("signal_log"))
  )
)


# ---- SERVER --------------------------------------------------
server <- function(input, output, session) {

  ohlc <- reactive({
    if (input$src == "CSV upload") req(input$upload)
    res <- tryCatch(load_ohlc(input$src, input$symbol, input$upload$datapath,
                              input$date_range[1], input$date_range[2]),
                    error = function(e) structure(conditionMessage(e), class = "load_error"))
    validate(need(!inherits(res, "load_error"), paste("Data load failed:", res)))
    validate(need(NROW(res) >= 40, "Fewer than 40 rows in range. Widen the dates."))
    res
  })

  chart_data <- reactive({
    validate(need(input$fast < input$slow, "Fast period must be below slow period."))
    apply_rule(make_bars(ohlc(), input$time_frame), input$fast, input$slow, input$sig,
               input$trend_filter, input$trend_n, input$ma_n)
  })

  output$k_close   <- renderText(sprintf("%.2f", tail(chart_data()$Close, 1)))
  output$k_change  <- renderText({ b <- chart_data(); sprintf("%+.1f%%", 100 * (tail(b$Close, 1) / b$Close[1] - 1)) })
  output$k_signals <- renderText({ b <- chart_data(); paste(sum(b$Signal == "Buy"), "/", sum(b$Signal == "Sell")) })
  output$k_bt      <- renderText({
    r <- backtest(chart_data())
    if (r$trades == 0) "no closed trade" else sprintf("%d trades, %+.1f%%", r$trades, 100 * r$total_return)
  })

  output$stock_chart <- renderPlot({
    b <- chart_data()
    g <- add_overlays(base_chart(b, input$chart_type), b, input$technical_indicators)
    if (input$labels) g <- add_annotations(g, b)
    print(g + labs(x = NULL, y = "Price") + theme_light() + theme(legend.position = "top"))
  })
  output$rsi_chart  <- renderPlot(rsi_panel(chart_data()))
  output$macd_chart <- renderPlot(macd_panel(chart_data()))

  output$signal_log <- renderTable({
    b <- chart_data()
    s <- b[b$Signal != "Hold", c("Date", "Close", "MACD", "SIGNAL", "Signal")]
    s$Date <- format(s$Date)
    s
  }, digits = 3)
}

shinyApp(ui, server)
