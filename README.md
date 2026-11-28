# Tedros Habtemariam BDA400 Assignment 6

This project is an interactive R Shiny portfolio dashboard for historical stock
analysis. It retrieves live data from Yahoo Finance and includes a bundled AAPL
CSV fallback for offline demonstration.

## Features

- Yahoo Finance symbol and date-range retrieval with error handling
- Daily, weekly, and monthly aggregation
- Line, area, and candlestick price charts
- Toggleable short SMA, long SMA, EMA, RSI, and MACD
- Adjustable indicator periods and RSI thresholds
- Buy/Sell annotations at moving-average crossover events
- Optional RSI confirmation for trading signals
- Summary metrics, signal table, recent-data table, and CSV download
- Responsive, accessible interface using Times New Roman

## Required packages

```r
install.packages(c("shiny", "ggplot2", "quantmod"))
```

## Run

1. Open this project folder in RStudio.
2. Run `shiny::runApp()` or open `app.R` and click **Run App**.
3. Choose Yahoo Finance or the bundled AAPL CSV.
4. Select a date range, time frame, chart type, indicators, and trading-rule
   parameters.
5. Click **Load or refresh data**.

## Verification

Run:

```r
source("test_app_logic.R")
```

Expected message: `All Assignment 6 logic tests passed.`

Before submission, upload the complete folder to the genuine public repository,
add the repository URL to the cover page, open that URL in a private browser
window, and confirm that every file is accessible.
