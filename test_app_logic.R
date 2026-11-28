# Logic verification for Tedros Habtemariam BDA400 Assignment 6.
# Run from the project folder: source("test_app_logic.R")

# Extract the function definitions without launching the Shiny application.
app_lines <- readLines("app.R", warn = FALSE)
stop_line <- grep("^# 3\\. User interface", app_lines)[1]
eval(parse(text = app_lines[1:(stop_line - 2L)]), envir = .GlobalEnv)

near <- function(a, b, tolerance = 1e-8) {
  isTRUE(all.equal(a, b, tolerance = tolerance, check.attributes = FALSE))
}

stopifnot(near(tail(sma_full(c(1, 2, 3, 4, 5), 3), 1), 4))
stopifnot(near(ema_full(c(10, 12, 15), 3), c(10, 11, 13)))
stopifnot(near(rsi_full(rep(10, 7), 5)[6], 50))

m <- macd_full(c(100, 102, 101, 105, 107, 106, 110), 3, 5, 2)
stopifnot(near(m$histogram, m$macd - m$signal))

d <- data.frame(
  date = as.Date("2026-01-01") + 0:5,
  open = c(10, 11, 12, 13, 14, 15),
  high = c(12, 13, 14, 15, 16, 17),
  low = c(9, 10, 11, 12, 13, 14),
  close = c(11, 12, 13, 14, 15, 16),
  volume = rep(100, 6)
)
weekly <- aggregate_ohlcv(d, "Weekly")
stopifnot(sum(weekly$volume) == 600)
stopifnot(min(weekly$low) == 9)
stopifnot(max(weekly$high) == 17)

stopifnot(validate_symbol("aapl") == "AAPL")
stopifnot(inherits(try(validate_symbol("bad ticker!"), silent = TRUE), "try-error"))

cat("All Assignment 6 logic tests passed.\n")

# Independent numerical and edge-case checks.
stopifnot(near(sma_full(1:5, 3), c(NA, NA, 2, 3, 4)))
stopifnot(all(is.na(sma_full(1:3, 50))))
stopifnot(all(is.na(rsi_full(1:3, 14))))
stopifnot(near(tail(rsi_full(1:10, 3), 1), 100))
stopifnot(near(tail(rsi_full(10:1, 3), 1), 0))
stopifnot(near(macd_full(rep(10, 8), 3, 5, 2)$macd, rep(0, 8)))
stopifnot(identical(aggregate_ohlcv(d, "Daily"), d))
monthly <- aggregate_ohlcv(d, "Monthly")
stopifnot(nrow(monthly) == 1, monthly$open == 10,
          monthly$close == 16, monthly$high == 17,
          monthly$low == 9, monthly$volume == 600)

# A deterministic sequence with both crossing directions.
p <- c(5, 4, 3, 4, 5, 4, 3)
fixture <- data.frame(date = as.Date("2026-01-01") + seq_along(p),
                      open = p, high = p + 1, low = p - 1,
                      close = p, volume = 100)
result <- add_indicators_and_signals(fixture, 2, 3, 2, 2, 3, 2,
                                    FALSE, 30, 70)
stopifnot(identical(result$signal, c("Hold", "Hold", "Hold", "Hold", "Buy", "Hold", "Sell")))
short <- add_indicators_and_signals(fixture, 20, 50, 14, 12, 26, 9,
                                   FALSE, 30, 70)
stopifnot(all(short$signal == "Hold"), all(is.na(short$long_ma)))
# Check missing-row removal through the CSV reader, not raw indicators.
f <- tempfile(fileext = ".csv")
fixture$close[2] <- NA_real_
write.csv(fixture, f, row.names = FALSE)
clean <- read_fallback_data(f)
unlink(f)
stopifnot(nrow(clean) == 6, all(complete.cases(clean)))
cat("Additional crossover, aggregation and edge-case tests passed.\n")
