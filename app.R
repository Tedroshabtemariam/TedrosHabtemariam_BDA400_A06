# BDA400 Assignment 6 - Technical Analysis using R, Visualization Phase
# Student: Tedros Habtemariam
# Required packages: shiny, ggplot2, quantmod

library(shiny)
library(ggplot2)
library(quantmod)

# -----------------------------------------------------------------------------
# 1. Technical-indicator functions
# -----------------------------------------------------------------------------

sma_full <- function(x, period) {
  n <- length(x)
  result <- rep(NA_real_, n)
  if (period > n) return(result)
  for (i in period:n) {
    result[i] <- sum(x[(i - period + 1):i]) / period
  }
  result
}

ema_full <- function(x, period) {
  result <- rep(NA_real_, length(x))
  if (length(x) == 0L) return(result)
  multiplier <- 2 / (period + 1)
  result[1] <- x[1]
  if (length(x) > 1L) {
    for (i in 2:length(x)) {
      result[i] <- (x[i] - result[i - 1]) * multiplier + result[i - 1]
    }
  }
  result
}

rsi_full <- function(x, period = 14L) {
  n <- length(x)
  result <- rep(NA_real_, n)
  if (n <= period) return(result)
  changes <- diff(x)
  gains <- ifelse(changes > 0, changes, 0)
  losses <- ifelse(changes < 0, -changes, 0)
  avg_gain <- sum(gains[1:period]) / period
  avg_loss <- sum(losses[1:period]) / period

  rsi_value <- function(gain, loss) {
    if (gain == 0 && loss == 0) return(50)
    if (loss == 0) return(100)
    if (gain == 0) return(0)
    100 - (100 / (1 + gain / loss))
  }

  result[period + 1L] <- rsi_value(avg_gain, avg_loss)
  if (n > period + 1L) {
    for (i in (period + 2L):n) {
      avg_gain <- (avg_gain * (period - 1L) + gains[i - 1L]) / period
      avg_loss <- (avg_loss * (period - 1L) + losses[i - 1L]) / period
      result[i] <- rsi_value(avg_gain, avg_loss)
    }
  }
  result
}

macd_full <- function(x, short_period = 12L, long_period = 26L,
                      signal_period = 9L) {
  macd_line <- ema_full(x, short_period) - ema_full(x, long_period)
  signal_line <- ema_full(macd_line, signal_period)
  list(
    macd = macd_line,
    signal = signal_line,
    histogram = macd_line - signal_line
  )
}

# -----------------------------------------------------------------------------
# 2. Data collection, validation, and time-frame conversion
# -----------------------------------------------------------------------------

validate_symbol <- function(symbol) {
  symbol <- toupper(trimws(symbol))
  if (!grepl("^[A-Z0-9.-]{1,12}$", symbol)) {
    stop("Enter a valid ticker containing letters, numbers, a period, or a hyphen.")
  }
  symbol
}

fetch_yahoo_data <- function(symbol, from, to) {
  symbol <- validate_symbol(symbol)
  x <- suppressWarnings(
    getSymbols(symbol, src = "yahoo", from = from, to = to,
               auto.assign = FALSE, warnings = FALSE)
  )
  d <- data.frame(
    date = as.Date(index(x)),
    open = as.numeric(Op(x)),
    high = as.numeric(Hi(x)),
    low = as.numeric(Lo(x)),
    close = as.numeric(Cl(x)),
    volume = as.numeric(Vo(x)),
    stringsAsFactors = FALSE
  )
  d <- d[complete.cases(d) & is.finite(d$close) & d$close > 0, ]
  if (!nrow(d)) stop("No usable Yahoo Finance observations returned.")
  d[order(d$date), ]
}

read_fallback_data <- function(path = "data/ohlcv.csv") {
  if (!file.exists(path)) stop("The bundled fallback file was not found.")
  d <- read.csv(path, stringsAsFactors = FALSE)
  required <- c("date", "open", "high", "low", "close", "volume")
  if (!all(required %in% names(d))) stop("Fallback data columns are invalid.")
  d$date <- as.Date(d$date)
  for (name in required[-1]) d[[name]] <- as.numeric(d[[name]])
  d <- d[complete.cases(d[, required]), required]
  d[order(d$date), ]
}

aggregate_ohlcv <- function(d, time_frame) {
  if (time_frame == "Daily") return(d)
  key <- if (time_frame == "Weekly") {
    format(d$date, "%G-%V")
  } else {
    format(d$date, "%Y-%m")
  }
  groups <- split(seq_len(nrow(d)), key)
  rows <- lapply(groups, function(idx) {
    data.frame(
      date = max(d$date[idx]),
      open = d$open[idx[1]],
      high = max(d$high[idx]),
      low = min(d$low[idx]),
      close = d$close[idx[length(idx)]],
      volume = sum(d$volume[idx]),
      stringsAsFactors = FALSE
    )
  })
  result <- do.call(rbind, rows)
  rownames(result) <- NULL
  result[order(result$date), ]
}

add_indicators_and_signals <- function(d, short_period, long_period, rsi_period,
                                       macd_short, macd_long, macd_signal,
                                       confirm_rsi, oversold, overbought) {
  d$short_ma <- sma_full(d$close, short_period)
  d$long_ma <- sma_full(d$close, long_period)
  d$ema <- ema_full(d$close, short_period)
  d$rsi <- rsi_full(d$close, rsi_period)
  m <- macd_full(d$close, macd_short, macd_long, macd_signal)
  d$macd <- m$macd
  d$macd_signal <- m$signal
  d$macd_histogram <- m$histogram

  d$signal <- "Hold"
  if (nrow(d) > 1L) {
    for (i in 2:nrow(d)) {
      valid_ma <- all(is.finite(c(d$short_ma[i], d$long_ma[i],
                                  d$short_ma[i - 1L], d$long_ma[i - 1L])))
      if (!valid_ma) next
      cross_up <- d$short_ma[i] > d$long_ma[i] &&
        d$short_ma[i - 1L] <= d$long_ma[i - 1L]
      cross_down <- d$short_ma[i] < d$long_ma[i] &&
        d$short_ma[i - 1L] >= d$long_ma[i - 1L]

      rsi_buy_ok <- !confirm_rsi || (is.finite(d$rsi[i]) && d$rsi[i] < overbought)
      rsi_sell_ok <- !confirm_rsi || (is.finite(d$rsi[i]) && d$rsi[i] > oversold)
      if (cross_up && rsi_buy_ok) d$signal[i] <- "Buy"
      if (cross_down && rsi_sell_ok) d$signal[i] <- "Sell"
    }
  }
  d
}

# -----------------------------------------------------------------------------
# 3. User interface
# -----------------------------------------------------------------------------

app_css <- "
body {font-family: 'Times New Roman', serif; background:#f5f7fb; color:#17233c;}
.navbar {background:#17365d !important; border:none;}
.navbar-default .navbar-brand, .navbar-default .navbar-nav>li>a {color:white !important;}
.well {background:white; border:1px solid #dbe3ee; border-radius:8px;}
.metric {background:white; border-left:5px solid #2e75b6; border-radius:7px;
         padding:12px 15px; margin:4px 0 12px; box-shadow:0 2px 8px rgba(20,50,90,.08);}
.metric-label {font-size:13px; color:#62748a;}
.metric-value {font-size:22px; font-weight:bold; color:#17365d;}
.status {padding:9px 12px; background:#eaf2f8; border-radius:5px; margin-bottom:10px;}
.help-block {font-size:12px; color:#637083;}
"

ui <- navbarPage(
  title = "Portfolio Technical Analysis",
  header = tags$head(tags$style(HTML(app_css))),
  tabPanel(
    "Dashboard",
    fluidRow(
      column(
        width = 3,
        wellPanel(
          h4("Data controls"),
          textInput("symbol", "Stock symbol", value = "AAPL"),
          selectInput("source", "Data source",
                      choices = c("Yahoo Finance (live)" = "Yahoo",
                                  "Bundled historical CSV" = "CSV")),
          dateRangeInput("date_range", "Date range",
                         start = Sys.Date() - 365, end = Sys.Date()),
          selectInput("time_frame", "Time frame",
                      choices = c("Daily", "Weekly", "Monthly")),
          selectInput("chart_type", "Price chart",
                      choices = c("Line", "Area", "Candlestick")),
          actionButton("refresh", "Load or refresh data",
                       class = "btn-primary", width = "100%"),
          hr(),
          h4("Indicators"),
          checkboxGroupInput(
            "indicators", "Show indicators",
            choices = c("Short SMA", "Long SMA", "EMA", "RSI", "MACD"),
            selected = c("Short SMA", "Long SMA", "RSI", "MACD")
          ),
          numericInput("short_period", "Short moving-average period", 20, 2, 100),
          numericInput("long_period", "Long moving-average period", 50, 3, 250),
          numericInput("rsi_period", "RSI period", 14, 2, 50),
          hr(),
          h4("Trading rule"),
          checkboxInput("confirm_rsi", "Require RSI confirmation", TRUE),
          sliderInput("rsi_thresholds", "RSI thresholds",
                      min = 10, max = 90, value = c(30, 70), step = 5),
          helpText("Buy and Sell labels mark actual moving-average crossings. RSI confirmation can filter extreme signals.")
        )
      ),
      column(
        width = 9,
        uiOutput("status_message"),
        fluidRow(
          column(3, uiOutput("last_close_card")),
          column(3, uiOutput("change_card")),
          column(3, uiOutput("signal_card")),
          column(3, uiOutput("range_card"))
        ),
        plotOutput("price_plot", height = "520px"),
        conditionalPanel("input.indicators.indexOf('RSI') >= 0",
                         plotOutput("rsi_plot", height = "220px")),
        conditionalPanel("input.indicators.indexOf('MACD') >= 0",
                         plotOutput("macd_plot", height = "250px"))
      )
    )
  ),
  tabPanel(
    "Data and Signals",
    fluidRow(
      column(12,
             h3("Filtered observations and trading signals"),
             downloadButton("download_data", "Download displayed data"),
             br(), br(),
             tableOutput("signal_table"),
             h4("Most recent observations"),
             tableOutput("data_table"))
    )
  ),
  tabPanel(
    "Method",
    h3("Dashboard method"),
    p("Yahoo Finance is the primary web source. The bundled historical file (ticker and provider unconfirmed) allows the dashboard to remain demonstrable when internet retrieval is unavailable."),
    tags$ul(
      tags$li("Line, area, and candlestick price views are available."),
      tags$li("SMA, EMA, RSI, and MACD are calculated from the selected time frame."),
      tags$li("Every indicator can be turned on or off."),
      tags$li("Buy occurs when the short SMA crosses above the long SMA; Sell occurs on the reverse crossing."),
      tags$li("Optional RSI confirmation filters signals at user-selected thresholds."),
      tags$li("Signals summarize historical prices and are not investment advice.")
    ),
    h4("MACD parameters"),
    fluidRow(
      column(3, numericInput("macd_short", "Short EMA", 12, 2, 50)),
      column(3, numericInput("macd_long", "Long EMA", 26, 3, 100)),
      column(3, numericInput("macd_signal", "Signal EMA", 9, 2, 50))
    )
  )
)

# -----------------------------------------------------------------------------
# 4. Server logic, plots, annotations, and downloads
# -----------------------------------------------------------------------------

server <- function(input, output, session) {
  source_status <- reactiveVal("Select settings and load data.")

  raw_data <- reactive({
    input$refresh
    from <- as.Date(input$date_range[1])
    to <- as.Date(input$date_range[2]) + 1
    if (from >= to) stop("The start date must be earlier than the end date.")

    if (input$source == "CSV") {
      source_status("Using the bundled historical CSV dataset (ticker unconfirmed).")
      return(read_fallback_data())
    }

    tryCatch({
      d <- fetch_yahoo_data(input$symbol, from, to)
      source_status(paste("Loaded", nrow(d), "observations from Yahoo Finance."))
      d
    }, error = function(e) {
      if (toupper(trimws(input$symbol)) == "AAPL") {
        source_status(paste("Yahoo retrieval failed; using bundled historical data (ticker unconfirmed).",
                            "Reason:", conditionMessage(e)))
        read_fallback_data()
      } else {
        stop(paste("Yahoo retrieval failed:", conditionMessage(e),
                   "Try the bundled CSV source."))
      }
    })
  })

  analysis_data <- reactive({
    d <- raw_data()
    d <- d[d$date >= as.Date(input$date_range[1]) &
             d$date <= as.Date(input$date_range[2]), ]
    validate(need(nrow(d) > 0, "No observations in the selected date range."))
    d <- aggregate_ohlcv(d, input$time_frame)

    short <- as.integer(input$short_period)
    long <- as.integer(input$long_period)
    validate(need(short < long, "The short MA period must be less than the long MA period."))
    validate(need(nrow(d) > 0, "No aggregated observations available."))

    ms <- if (is.null(input$macd_short)) 12L else as.integer(input$macd_short)
    ml <- if (is.null(input$macd_long)) 26L else as.integer(input$macd_long)
    mg <- if (is.null(input$macd_signal)) 9L else as.integer(input$macd_signal)
    validate(need(ms < ml, "The short MACD period must be less than the long MACD period."))

    add_indicators_and_signals(
      d, short, long, as.integer(input$rsi_period), ms, ml, mg,
      isTRUE(input$confirm_rsi), input$rsi_thresholds[1], input$rsi_thresholds[2]
    )
  })

  output$status_message <- renderUI({
    {
      d <- analysis_data()
      tags$div(class = "status", strong("Data status: "), source_status(),
               if (nrow(d) <= input$long_period) tags$p("Long SMA/crossover signals may be unavailable: choose a longer date range or shorter MA periods."),
               if (nrow(d) <= input$rsi_period) tags$p("RSI unavailable until sufficient observations exist."))
    }
  })

  metric_card <- function(label, value) {
    tags$div(class = "metric", tags$div(class = "metric-label", label),
             tags$div(class = "metric-value", value))
  }

  output$last_close_card <- renderUI({
    d <- analysis_data(); metric_card("Last close", paste0("$", format(round(tail(d$close, 1), 2), nsmall = 2)))
  })
  output$change_card <- renderUI({
    d <- analysis_data(); pct <- 100 * (tail(d$close, 1) / d$close[1] - 1)
    metric_card("Range return", paste0(sprintf("%+.2f", pct), "%"))
  })
  output$signal_card <- renderUI({
    d <- analysis_data(); non_hold <- d[d$signal != "Hold", ]
    value <- if (nrow(non_hold)) tail(non_hold$signal, 1) else "No crossing"
    metric_card("Latest signal", value)
  })
  output$range_card <- renderUI({
    d <- analysis_data(); metric_card("Observations", format(nrow(d), big.mark = ","))
  })

  output$price_plot <- renderPlot({
    d <- analysis_data()
    d$up <- d$close >= d$open
    p <- ggplot(d, aes(x = date))
    if (input$chart_type == "Line") {
      p <- p + geom_line(aes(y = close), linewidth = 0.75, color = "#17365d")
    } else if (input$chart_type == "Area") {
      p <- p + geom_area(aes(y = close), fill = "#9dc3e6", alpha = 0.55) +
        geom_line(aes(y = close), linewidth = 0.65, color = "#17365d")
    } else {
      width_days <- switch(input$time_frame, Daily = 0.7, Weekly = 4.5, Monthly = 18)
      p <- p +
        geom_segment(aes(xend = date, y = low, yend = high), color = "#4f5d6b") +
        geom_rect(aes(xmin = date - width_days / 2, xmax = date + width_days / 2,
                      ymin = pmin(open, close), ymax = pmax(open, close), fill = up),
                  color = "#4f5d6b", linewidth = 0.2) +
        scale_fill_manual(values = c(`TRUE` = "#3a9d5d", `FALSE` = "#d9534f"),
                          guide = "none")
    }

    if ("Short SMA" %in% input$indicators)
      p <- p + geom_line(aes(y = short_ma, color = "Short SMA"), linewidth = 0.75, na.rm = TRUE)
    if ("Long SMA" %in% input$indicators)
      p <- p + geom_line(aes(y = long_ma, color = "Long SMA"), linewidth = 0.75, na.rm = TRUE)
    if ("EMA" %in% input$indicators)
      p <- p + geom_line(aes(y = ema, color = "EMA"), linewidth = 0.7, linetype = 2, na.rm = TRUE)

    events <- d[d$signal != "Hold", ]
    if (nrow(events)) {
      p <- p +
        geom_point(data = events, aes(y = close, shape = signal, color = signal), size = 3) +
        geom_text(data = events, aes(y = close, label = signal, color = signal),
                  vjust = ifelse(events$signal == "Buy", 1.8, -1),
                  size = 3.2, fontface = "bold", check_overlap = TRUE)
    }

    p +
      scale_color_manual(values = c("Short SMA" = "#ed7d31", "Long SMA" = "#7030a0",
                                    "EMA" = "#00a6a6", "Buy" = "#14833b", "Sell" = "#c62828")) +
      scale_shape_manual(values = c("Buy" = 24, "Sell" = 25)) +
      labs(title = paste(if (input$source == "CSV" || grepl("using bundled", source_status(), fixed = TRUE)) "Bundled historical data" else validate_symbol(input$symbol),
                         input$time_frame, "price and trading signals"),
           subtitle = "Moving-average crossovers with optional RSI confirmation",
           x = NULL, y = "Price (USD)", color = NULL, shape = NULL) +
      theme_minimal(base_family = "serif", base_size = 12) +
      theme(plot.title = element_text(face = "bold", color = "#17365d"),
            legend.position = "bottom", panel.grid.minor = element_blank())
  })

  output$rsi_plot <- renderPlot({
    d <- analysis_data(); req("RSI" %in% input$indicators)
    ggplot(d, aes(date, rsi)) +
      geom_line(color = "#2e75b6", linewidth = 0.75, na.rm = TRUE) +
      geom_hline(yintercept = input$rsi_thresholds, linetype = 2,
                 color = c("#14833b", "#c62828")) +
      coord_cartesian(ylim = c(0, 100)) +
      labs(title = "Relative Strength Index", x = NULL, y = "RSI") +
      theme_minimal(base_family = "serif", base_size = 11) +
      theme(plot.title = element_text(face = "bold"), panel.grid.minor = element_blank())
  })

  output$macd_plot <- renderPlot({
    d <- analysis_data(); req("MACD" %in% input$indicators)
    ggplot(d, aes(date)) +
      geom_col(aes(y = macd_histogram, fill = macd_histogram >= 0), width = 1,
               show.legend = FALSE) +
      geom_line(aes(y = macd, color = "MACD"), linewidth = 0.7) +
      geom_line(aes(y = macd_signal, color = "Signal"), linewidth = 0.7) +
      scale_fill_manual(values = c(`TRUE` = "#8bcf9d", `FALSE` = "#efa5a2")) +
      scale_color_manual(values = c("MACD" = "#17365d", "Signal" = "#ed7d31")) +
      labs(title = "Moving Average Convergence Divergence", x = NULL,
           y = "MACD", color = NULL) +
      theme_minimal(base_family = "serif", base_size = 11) +
      theme(plot.title = element_text(face = "bold"), legend.position = "bottom",
            panel.grid.minor = element_blank())
  })

  output$signal_table <- renderTable({
    d <- analysis_data(); events <- d[d$signal != "Hold", c("date", "close", "rsi", "signal")]
    if (!nrow(events)) return(data.frame(Message = "No Buy or Sell crossing occurred in this range."))
    events$close <- round(events$close, 2); events$rsi <- round(events$rsi, 2)
    tail(events, 20)
  }, striped = TRUE, bordered = TRUE, spacing = "s")

  output$data_table <- renderTable({
    d <- analysis_data(); out <- tail(d[, c("date", "open", "high", "low", "close", "volume", "signal")], 15)
    out[, c("open", "high", "low", "close")] <- round(out[, c("open", "high", "low", "close")], 2)
    out
  }, striped = TRUE, bordered = TRUE, spacing = "s")

  output$download_data <- downloadHandler(
    filename = function() paste0(if (input$source == "CSV" || grepl("using bundled", source_status(), fixed = TRUE)) "Bundled historical data" else validate_symbol(input$symbol),
                                 "_technical_analysis.csv"),
    content = function(file) write.csv(analysis_data(), file, row.names = FALSE)
  )
}

shinyApp(ui = ui, server = server)
