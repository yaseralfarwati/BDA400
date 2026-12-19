# Assignment 6 – Technical Analysis using R, Visualization Phase

**Name:** Yaser Alfarwati
**Course:** BDA400 – Data Science Tools and Techniques
**Repository:** https://github.com/yaseralfarwati/BDA400/tree/main/A06_files/A06

## Project description
A portfolio dashboard built with R Shiny. It fetches historical stock data from Yahoo Finance
(`quantmod`) and visualizes it with `ggplot2`.

- **Widgets:** stock symbol (list or typed), date range, time frame (Daily / Weekly / Monthly), chart type
- **Chart types:** line, candlestick and area
- **Indicators (each can be turned on/off):** Moving Averages (SMA short/long), EMA, RSI, MACD.
  These use the functions I wrote in Assignment 5.
- **Trading rule:** Moving Average crossover. The short SMA crossing above the long SMA is a **Buy**,
  crossing below is a **Sell**, and anything else is a **Hold**. The MA periods can be changed with sliders.
- **Annotations:** Buy/Sell signals are labelled on the bars of the price chart, and a table lists the latest signals.
- **Error handling:** a bad symbol, no internet, or too little data shows a message instead of crashing.

## How to run
1. Install the packages once: `install.packages(c("shiny", "ggplot2", "quantmod"))`
2. Open `app.R` in RStudio and click **Run App**.
