# =====================================================================
# BDA400 - Assignment 6: Technical Analysis using R, Visualization Phase
# Name: Yaser Alfarwati
# Portfolio dashboard in R Shiny: fetches stock data from Yahoo Finance,
# draws line / candlestick / area charts, overlays indicators (SMA, EMA,
# RSI, MACD) that can be turned on and off, and annotates Buy/Sell signals.
# Run: open this file in RStudio and click "Run App" (or shiny::runApp("app.R"))
# =====================================================================


# ---------------------------------------------------------------------
# STEP 1: Data Collection and Setup
# ---------------------------------------------------------------------
# Data source: Yahoo Finance (through quantmod::getSymbols)
# Install the packages once if needed:
# install.packages(c("shiny", "ggplot2", "quantmod"))
library(shiny)
library(ggplot2)
library(quantmod)

# Fetch historical stock data, with error handling for a bad symbol,
# no internet connection, or an empty date range
fetch_stock <- function(symbol, start_date, end_date) {
  data <- tryCatch(
    getSymbols(symbol, src = "yahoo", from = start_date, to = end_date,
               auto.assign = FALSE),
    error = function(e) NULL
  )
  if (is.null(data) || nrow(data) == 0) return(NULL)
  data <- na.omit(data)                      # drop days with missing prices
  colnames(data) <- c("Open", "High", "Low", "Close", "Volume", "Adjusted")
  data
}


# ---------------------------------------------------------------------
# Indicator functions from Assignment 5 (base R, no libraries)
# ---------------------------------------------------------------------
sma <- function(data, period) {
  if (length(data) < period) stop("Data length should be greater than or equal to the period")
  sma_values <- numeric(length(data) - period + 1)
  for (i in 1:(length(data) - period + 1)) {
    sma_values[i] <- sum(data[i:(i + period - 1)]) / period
  }
  sma_values
}

ema <- function(data, period) {
  multiplier <- 2 / (period + 1)
  ema_values <- numeric(length(data))
  for (i in seq_along(data)) {
    if (i == 1) ema_values[i] <- data[i]
    else ema_values[i] <- (data[i] - ema_values[i - 1]) * multiplier + ema_values[i - 1]
  }
  ema_values
}

macd <- function(data, short_period, long_period, signal_period) {
  macd_line   <- ema(data, short_period) - ema(data, long_period)
  signal_line <- ema(macd_line, signal_period)
  list(macd_line = macd_line, signal_line = signal_line,
       histogram = macd_line - signal_line)
}

rsi <- function(data, period) {
  diff_values <- data[-1] - data[-length(data)]
  gains  <- ifelse(diff_values > 0, diff_values, 0)
  losses <- ifelse(diff_values < 0, abs(diff_values), 0)
  rsi_values <- rep(NA_real_, length(data))
  if (length(diff_values) < period) return(rsi_values)
  avg_gain <- sum(gains[1:period]) / period
  avg_loss <- sum(losses[1:period]) / period
  for (i in (period + 1):length(data)) {
    avg_gain <- (avg_gain * (period - 1) + gains[i - 1]) / period
    avg_loss <- (avg_loss * (period - 1) + losses[i - 1]) / period
    rsi_values[i] <- if (avg_loss == 0) 100 else 100 - 100 / (1 + avg_gain / avg_loss)
  }
  rsi_values
}

crossover <- function(arr1, arr2) {
  if (length(arr1) != length(arr2)) stop("Both arrays should have the same length")
  signals <- rep("None", length(arr1))
  for (i in 2:length(arr1)) {
    if (any(is.na(c(arr1[i], arr2[i], arr1[i - 1], arr2[i - 1])))) next
    if (arr1[i] > arr2[i] && arr1[i - 1] <= arr2[i - 1]) signals[i] <- "Up"
    else if (arr1[i] < arr2[i] && arr1[i - 1] >= arr2[i - 1]) signals[i] <- "Down"
  }
  signals
}

# SMA padded with NA at the start so it lines up with the price dates
sma_aligned <- function(x, period) {
  if (length(x) < period) return(rep(NA_real_, length(x)))
  c(rep(NA_real_, period - 1), sma(x, period))
}


# ---------------------------------------------------------------------
# STEP 4 (logic): Trading rule - Moving Average Crossover
# Short MA crosses ABOVE long MA -> "Buy"
# Short MA crosses BELOW long MA -> "Sell"
# Otherwise                      -> "Hold"
# ---------------------------------------------------------------------
build_frame <- function(xts_data, short_n, long_n, rsi_n) {
  df <- data.frame(Date = as.Date(index(xts_data)), coredata(xts_data))
  df$ShortMA <- sma_aligned(df$Close, short_n)
  df$LongMA  <- sma_aligned(df$Close, long_n)
  df$EMA     <- ema(df$Close, short_n)
  df$RSI     <- rsi(df$Close, rsi_n)
  m <- macd(df$Close, 12, 26, 9)
  df$MACD <- m$macd_line; df$MACDSignal <- m$signal_line; df$MACDHist <- m$histogram
  cross <- crossover(df$ShortMA, df$LongMA)
  df$Signal <- ifelse(cross == "Up", "Buy", ifelse(cross == "Down", "Sell", "Hold"))
  df
}


# ---------------------------------------------------------------------
# STEP 2: Shiny app skeleton - UI with interactive widgets
# ---------------------------------------------------------------------
ui <- fluidPage(
  titlePanel("Portfolio Dashboard - Technical Analysis"),
  sidebarLayout(
    sidebarPanel(
      selectInput("symbol", "Stock Symbol:",
                  choices = c("AAPL", "MSFT", "GOOGL", "AMZN", "TSLA", "SHOP.TO", "RY.TO")),
      textInput("custom_symbol", "Or type another symbol:", ""),
      dateRangeInput("date_range", "Select Date Range:",
                     start = "2023-01-01", end = "2024-12-31"),
      selectInput("time_frame", "Select Time Frame:",
                  choices = c("Daily", "Weekly", "Monthly")),
      radioButtons("chart_type", "Chart Type:",
                   choices = c("Line", "Candlestick", "Area"), inline = TRUE),
      checkboxGroupInput("technical_indicators", "Technical Indicators (on/off):",
                         choices = c("Moving Averages", "EMA", "RSI", "MACD"),
                         selected = c("Moving Averages")),
      sliderInput("short_n", "Short MA period:", min = 5, max = 50, value = 20),
      sliderInput("long_n", "Long MA period:", min = 20, max = 200, value = 50),
      sliderInput("rsi_n", "RSI period:", min = 5, max = 30, value = 14),
      checkboxInput("show_signals", "Show Buy/Sell signals on chart", TRUE)
    ),
    mainPanel(
      plotOutput("stock_chart", height = "430px"),
      conditionalPanel("input.technical_indicators.indexOf('RSI') > -1",
                       plotOutput("rsi_chart", height = "180px")),
      conditionalPanel("input.technical_indicators.indexOf('MACD') > -1",
                       plotOutput("macd_chart", height = "180px")),
      h4("Latest trading signals"),
      tableOutput("signal_table")
    )
  )
)


server <- function(input, output, session) {

  # Fetch data whenever the symbol or date range changes
  raw_data <- reactive({
    sym <- if (nzchar(trimws(input$custom_symbol))) toupper(trimws(input$custom_symbol)) else input$symbol
    d <- fetch_stock(sym, input$date_range[1], input$date_range[2])
    validate(need(!is.null(d), paste("Could not load data for", sym,
                                     "- check the symbol, dates or internet connection.")))
    d
  })

  # Filter by time frame (daily / weekly / monthly bars) and add indicators
  chart_data <- reactive({
    d <- raw_data()
    d <- d[index(d) >= input$date_range[1] & index(d) <= input$date_range[2]]
    d <- switch(input$time_frame,
                "Daily"   = d,
                "Weekly"  = to.weekly(d, OHLC = TRUE),
                "Monthly" = to.monthly(d, OHLC = TRUE))
    d <- d[, 1:5]
    colnames(d) <- c("Open", "High", "Low", "Close", "Volume")
    validate(need(input$short_n < input$long_n, "Short MA period must be smaller than Long MA period."))
    validate(need(nrow(d) >= 3, "Not enough bars - pick a longer date range."))
    build_frame(d, input$short_n, input$long_n, input$rsi_n)
  })

  # -------------------------------------------------------------------
  # STEP 2: Visualize stock data (line / candlestick / area)
  # STEP 3: Overlay technical indicators as layers (on/off by checkbox)
  # STEP 4: Annotate bars with Buy/Sell signals
  # -------------------------------------------------------------------
  output$stock_chart <- renderPlot({
    df <- chart_data()
    p <- ggplot(df, aes(x = Date))

    if (input$chart_type == "Line") {
      p <- p + geom_line(aes(y = Close), color = "black")
    } else if (input$chart_type == "Area") {
      p <- p + geom_area(aes(y = Close), fill = "steelblue", alpha = 0.3) +
        geom_line(aes(y = Close), color = "steelblue") +
        coord_cartesian(ylim = range(df$Low, df$High))
    } else {  # Candlestick: wick = high/low, body = open/close
      df$Dir <- ifelse(df$Close >= df$Open, "Up", "Down")
      p <- p + geom_segment(data = df, aes(xend = Date, y = Low, yend = High, color = Dir)) +
        geom_segment(data = df, aes(xend = Date, y = Open, yend = Close, color = Dir), linewidth = 2.5) +
        scale_color_manual(values = c(Up = "forestgreen", Down = "firebrick"), guide = "none")
    }

    if ("Moving Averages" %in% input$technical_indicators) {
      p <- p + geom_line(aes(y = ShortMA), color = "orange", linewidth = 0.8, na.rm = TRUE) +
        geom_line(aes(y = LongMA), color = "purple", linewidth = 0.8, na.rm = TRUE)
    }
    if ("EMA" %in% input$technical_indicators) {
      p <- p + geom_line(aes(y = EMA), color = "deepskyblue3", linetype = "dashed")
    }

    if (input$show_signals) {
      sig <- df[df$Signal != "Hold", ]
      if (nrow(sig) > 0) {
        p <- p + geom_point(data = sig, aes(y = Close, shape = Signal, fill = Signal), size = 3.5) +
          geom_label(data = sig, aes(y = Close, label = Signal, fill = Signal),
                     vjust = ifelse(sig$Signal == "Buy", 1.6, -0.6), size = 3, color = "white",
                     show.legend = FALSE) +
          scale_shape_manual(values = c(Buy = 24, Sell = 25)) +
          scale_fill_manual(values = c(Buy = "forestgreen", Sell = "firebrick"))
      }
    }

    sym <- if (nzchar(trimws(input$custom_symbol))) toupper(trimws(input$custom_symbol)) else input$symbol
    # Subtitle works as the legend for the indicator lines
    key <- c(if ("Moving Averages" %in% input$technical_indicators)
               paste0("Orange = SMA ", input$short_n, ", Purple = SMA ", input$long_n),
             if ("EMA" %in% input$technical_indicators)
               paste0("Dashed blue = EMA ", input$short_n))
    p + labs(title = paste(sym, "-", input$time_frame, input$chart_type, "chart"),
             subtitle = if (length(key)) paste(key, collapse = "   |   ") else NULL,
             x = NULL, y = "Price") +
      theme_minimal() + theme(legend.position = "bottom")
  })

  output$rsi_chart <- renderPlot({
    df <- chart_data()
    ggplot(df, aes(Date, RSI)) + geom_line(color = "darkorange", na.rm = TRUE) +
      geom_hline(yintercept = c(30, 70), linetype = "dashed", color = "grey40") +
      labs(title = paste0("RSI (", input$rsi_n, ")  - above 70 overbought, below 30 oversold"),
           x = NULL, y = NULL) +
      ylim(0, 100) + theme_minimal()
  })

  output$macd_chart <- renderPlot({
    df <- chart_data()
    ggplot(df, aes(Date)) +
      geom_col(aes(y = MACDHist, fill = MACDHist > 0), show.legend = FALSE) +
      geom_line(aes(y = MACD), color = "blue") +
      geom_line(aes(y = MACDSignal), color = "red") +
      scale_fill_manual(values = c("TRUE" = "forestgreen", "FALSE" = "firebrick")) +
      labs(title = "MACD (12, 26, 9) - blue = MACD, red = signal", x = NULL, y = NULL) +
      theme_minimal()
  })

  # Table of the most recent Buy/Sell signals
  output$signal_table <- renderTable({
    df <- chart_data()
    sig <- df[df$Signal != "Hold", c("Date", "Close", "Signal")]
    if (nrow(sig) == 0) return(data.frame(Message = "No crossovers in this range - Hold"))
    sig$Date <- format(sig$Date)
    tail(sig[order(sig$Date), ], 8)
  })
}

shinyApp(ui, server)
