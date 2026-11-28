# =============================================================================
# BDA400 Data Science Tools and Techniques
# Assignment 6: Technical Analysis using R, Visualization Phase
# Student: Tushar Midha
#
# Portfolio dashboard built with R Shiny, ggplot2 and quantmod.
# Run it with:  shiny::runApp("TusharMidha_BDA400_Assignment6.R")
#
# Sections (one per task in the assignment):
#   STEP 1  Data collection and setup
#   STEP 2  Visualizing stock data (Shiny skeleton, widgets, charts)
#   STEP 3  Overlay technical indicators (with on/off toggles)
#   STEP 4  Trading rules and annotations
# The indicator functions come from Assignment 5 (base R, no libraries).
# =============================================================================


# =============================================================================
# STEP 1: DATA COLLECTION AND SETUP
# =============================================================================

# Install any missing packages, then load them
needed_packages <- c("shiny", "ggplot2", "quantmod")
missing_packages <- needed_packages[!vapply(needed_packages, requireNamespace,
                                            logical(1), quietly = TRUE)]
if (length(missing_packages) > 0) install.packages(missing_packages)

library(shiny)
library(ggplot2)
library(quantmod)

# Data source: Yahoo Finance through quantmod::getSymbols()
# Symbols come from the portfolio used in Assignment 2
portfolio <- c("AAPL", "MSFT", "GOOGL", "AMZN", "NVDA")

# Download daily OHLC data for one symbol. Returns a data frame, or NULL if the
# download fails (bad symbol, no internet, no data in the range).
fetch_stock <- function(symbol, start, end) {
  symbol <- toupper(trimws(symbol))
  tryCatch({
    xt <- getSymbols(symbol, src = "yahoo", from = start, to = end, auto.assign = FALSE)
    df <- data.frame(Date = index(xt), coredata(xt))
    names(df)[2:7] <- c("Open", "High", "Low", "Close", "Volume", "Adjusted")
    df <- df[complete.cases(df[, c("Open", "High", "Low", "Close")]), ]  # drop missing rows
    df <- df[order(df$Date), ]
    if (nrow(df) == 0) stop("no rows returned")
    df
  }, error = function(e) NULL)
}

# Convert daily bars to weekly or monthly bars (first open, highest high,
# lowest low, last close, total volume)
resample_ohlc <- function(df, frame) {
  if (frame == "Daily") return(df)
  key <- if (frame == "Weekly") format(df$Date, "%G-%V") else format(df$Date, "%Y-%m")
  pieces <- lapply(split(df, key), function(g) {
    data.frame(Date = max(g$Date), Open = g$Open[1], High = max(g$High),
               Low = min(g$Low), Close = g$Close[nrow(g)], Volume = sum(g$Volume))
  })
  out <- do.call(rbind, pieces)
  rownames(out) <- NULL
  out[order(out$Date), ]
}


# ----- Indicator functions from Assignment 5 (base R only) -------------------

sma <- function(data, period) {
  if (length(data) < period) stop("Data length should be greater than or equal to the period")
  sma_values <- numeric(0)
  for (i in 1:(length(data) - period + 1)) {
    current_window <- data[i:(i + period - 1)]
    sma_values[i] <- sum(current_window) / period
  }
  return(sma_values)
}

ema <- function(data, period) {
  multiplier <- 2 / (period + 1)
  ema_values <- numeric(length(data))
  for (i in seq_along(data)) {
    if (i == 1) {
      ema_values[i] <- data[i]
    } else {
      ema_values[i] <- (data[i] - ema_values[i - 1]) * multiplier + ema_values[i - 1]
    }
  }
  return(ema_values)
}

macd <- function(data, short_period, long_period, signal_period) {
  short_ema <- ema(data, short_period)
  long_ema  <- ema(data, long_period)
  macd_line <- short_ema - long_ema
  signal_line <- ema(macd_line, signal_period)
  histogram <- macd_line - signal_line
  return(list(macd_line = macd_line, signal_line = signal_line, histogram = histogram))
}

rsi <- function(data, period) {
  n <- length(data)
  rsi_values <- rep(NA_real_, n)
  if (n <= period) return(rsi_values)
  diff_values <- diff(data)
  gains  <- numeric(length(diff_values))
  losses <- numeric(length(diff_values))
  for (i in seq_along(diff_values)) {
    if (diff_values[i] > 0) gains[i] <- diff_values[i] else losses[i] <- abs(diff_values[i])
  }
  avg_gain <- mean(gains[1:period])
  avg_loss <- mean(losses[1:period])
  for (i in (period + 1):n) {
    avg_gain <- (avg_gain * (period - 1) + gains[i - 1]) / period
    avg_loss <- (avg_loss * (period - 1) + losses[i - 1]) / period
    rs <- avg_gain / avg_loss
    rsi_values[i] <- 100 - (100 / (1 + rs))
  }
  return(rsi_values)
}

crossover <- function(arr1, arr2) {
  if (length(arr1) != length(arr2)) stop("Both arrays should have the same length")
  crossover_signals <- character(length(arr1))
  crossover_signals[1] <- "None"
  for (i in seq_along(arr1)[-1]) {
    if (arr1[i] > arr2[i] && arr1[i - 1] <= arr2[i - 1]) {
      crossover_signals[i] <- "Up"
    } else if (arr1[i] < arr2[i] && arr1[i - 1] >= arr2[i - 1]) {
      crossover_signals[i] <- "Down"
    } else {
      crossover_signals[i] <- "None"
    }
  }
  return(crossover_signals)
}

crossunder <- function(arr1, arr2) {
  if (length(arr1) != length(arr2)) stop("Both arrays should have the same length")
  crossunder_signals <- character(length(arr1))
  crossunder_signals[1] <- "None"
  for (i in seq_along(arr1)[-1]) {
    if (arr1[i] < arr2[i] && arr1[i - 1] >= arr2[i - 1]) {
      crossunder_signals[i] <- "True"
    } else {
      crossunder_signals[i] <- "False"
    }
  }
  return(crossunder_signals)
}


# =============================================================================
# STEP 3 (helper): COMPUTE THE INDICATOR COLUMNS
# =============================================================================
# Adds SMA_short, SMA_long, RSI, MACD, MACD_signal and MACD_hist to the data.
# Windows longer than the data leave the column as NA instead of failing.
add_indicators <- function(df, short_n, long_n, rsi_n, macd_s, macd_l, macd_sig) {
  n <- nrow(df)
  pad_left <- function(x) c(rep(NA_real_, n - length(x)), x)   # align sma() output

  df$SMA_short <- if (n >= short_n) pad_left(sma(df$Close, short_n)) else NA_real_
  df$SMA_long  <- if (n >= long_n)  pad_left(sma(df$Close, long_n))  else NA_real_
  df$RSI       <- rsi(df$Close, rsi_n)

  m <- macd(df$Close, macd_s, macd_l, macd_sig)
  df$MACD        <- m$macd_line
  df$MACD_signal <- m$signal_line
  df$MACD_hist   <- m$histogram
  df
}


# =============================================================================
# STEP 4: TRADING RULES
# =============================================================================
# Moving average crossover rule:
#   Buy  : short SMA crosses above long SMA
#   Sell : short SMA crosses below long SMA
#   Hold : every other bar
# Optional RSI filter: no Buy when RSI is above 70, no Sell when RSI is below 30.
make_signals <- function(df, use_rsi_filter = FALSE) {
  n <- nrow(df)
  signal <- rep("Hold", n)
  if (n < 2) return(signal)

  short <- df$SMA_short
  long  <- df$SMA_long
  valid <- !is.na(short) & !is.na(long)
  valid_prev <- c(FALSE, valid[-n])        # the previous bar must also be valid
  if (!any(valid & valid_prev)) return(signal)

  short0 <- ifelse(valid, short, 0)        # placeholders, masked out below
  long0  <- ifelse(valid, long, 0)

  up   <- crossover(short0, long0) == "Up"        & valid & valid_prev
  down <- crossunder(short0, long0) == "True"     & valid & valid_prev

  if (use_rsi_filter) {
    up   <- up   & (is.na(df$RSI) | df$RSI < 70)
    down <- down & (is.na(df$RSI) | df$RSI > 30)
  }

  signal[up]   <- "Buy"
  signal[down] <- "Sell"
  signal
}


# =============================================================================
# STEP 2 and 3: BUILD THE CHART (price chart plus indicator layers)
# =============================================================================
build_chart <- function(d, chart_type, indicators, show_signals, symbol, frame,
                        short_n, long_n) {
  # Every layer carries a 'panel' column so facets can stack Price, RSI and MACD
  panels <- c("Price", if ("RSI" %in% indicators) "RSI", if ("MACD" %in% indicators) "MACD")
  d$panel <- factor("Price", levels = panels)

  p <- ggplot(d, aes(x = Date)) +
    facet_grid(panel ~ ., scales = "free_y") +
    labs(x = NULL, y = NULL) +
    theme_minimal(base_size = 13) +
    theme(legend.position = "none", strip.text.y = element_text(angle = 0, face = "bold"))

  # --- Chart type chosen by the user ---
  if (chart_type == "Line") {
    p <- p + geom_line(aes(y = Close), color = "#37474f", linewidth = 0.8)
  } else if (chart_type == "Area") {
    p <- p +
      geom_ribbon(aes(ymin = min(Close), ymax = Close), fill = "#90a4ae", alpha = 0.4) +
      geom_line(aes(y = Close), color = "#37474f", linewidth = 0.7)
  } else {  # Candlestick: thin wick (high to low) and thick body (open to close)
    d$dir <- ifelse(d$Close >= d$Open, "Up", "Down")
    p <- p +
      geom_linerange(data = d, aes(ymin = Low, ymax = High, color = dir), linewidth = 0.4) +
      geom_linerange(data = d, aes(ymin = pmin(Open, Close), ymax = pmax(Open, Close),
                                   color = dir), linewidth = 2) +
      scale_color_manual(values = c(Up = "#2e7d32", Down = "#c62828"))
  }

  # --- Overlay 1: moving averages on the price panel (toggle) ---
  if ("Moving Averages" %in% indicators) {
    p <- p +
      geom_line(aes(y = SMA_short), color = "#1e88e5", linewidth = 0.9, na.rm = TRUE) +
      geom_line(aes(y = SMA_long),  color = "#fb8c00", linewidth = 0.9, na.rm = TRUE)
  }

  # --- Overlay 2: RSI in its own panel with 30 and 70 guide lines (toggle) ---
  if ("RSI" %in% indicators) {
    r <- d; r$panel <- factor("RSI", levels = panels)
    guides <- data.frame(panel = factor("RSI", levels = panels), y = c(30, 70))
    p <- p +
      geom_line(data = r, aes(y = RSI), color = "#8e24aa", linewidth = 0.8, na.rm = TRUE) +
      geom_hline(data = guides, aes(yintercept = y), linetype = "dashed", color = "grey50")
  }

  # --- Overlay 3: MACD line, signal line and histogram in its own panel (toggle) ---
  if ("MACD" %in% indicators) {
    m <- d; m$panel <- factor("MACD", levels = panels)
    p <- p +
      geom_col(data = m, aes(y = MACD_hist), fill = "grey70", na.rm = TRUE) +
      geom_line(data = m, aes(y = MACD), color = "#1e88e5", linewidth = 0.8, na.rm = TRUE) +
      geom_line(data = m, aes(y = MACD_signal), color = "#e53935", linewidth = 0.8, na.rm = TRUE)
  }

  # --- Annotations: mark Buy and Sell bars (toggle) ---
  if (show_signals) {
    buys  <- d[d$Signal == "Buy", ]
    sells <- d[d$Signal == "Sell", ]
    if (nrow(buys) > 0) {
      p <- p +
        geom_point(data = buys, aes(y = Low), shape = 24, size = 3.5, fill = "#2e7d32",
                   color = "black") +
        geom_text(data = buys, aes(y = Low, label = Signal), vjust = 2.3,
                  color = "#2e7d32", fontface = "bold", size = 3.5)
    }
    if (nrow(sells) > 0) {
      p <- p +
        geom_point(data = sells, aes(y = High), shape = 25, size = 3.5, fill = "#c62828",
                   color = "black") +
        geom_text(data = sells, aes(y = High, label = Signal), vjust = -1.4,
                  color = "#c62828", fontface = "bold", size = 3.5)
    }
  }

  title_text <- paste0(symbol, " (", frame, ")")
  sub_text <- if ("Moving Averages" %in% indicators) {
    paste0("Blue: SMA ", short_n, "   Orange: SMA ", long_n)
  } else NULL
  p + ggtitle(title_text, subtitle = sub_text)
}


# =============================================================================
# STEP 2: SHINY APP (user interface and server)
# =============================================================================
ui <- fluidPage(
  titlePanel("Portfolio Dashboard: Technical Analysis"),
  sidebarLayout(
    sidebarPanel(
      width = 3,
      selectInput("symbol", "Portfolio stock:", choices = portfolio),
      textInput("custom_symbol", "Or type any Yahoo Finance symbol:", value = ""),
      dateRangeInput("date_range", "Select Date Range:",
                     start = Sys.Date() - 365, end = Sys.Date()),
      selectInput("time_frame", "Select Time Frame:", choices = c("Daily", "Weekly", "Monthly")),
      selectInput("chart_type", "Chart type:", choices = c("Candlestick", "Line", "Area")),
      checkboxGroupInput("technical_indicators", "Technical indicators (overlay on/off):",
                         choices = c("Moving Averages", "RSI", "MACD"),
                         selected = "Moving Averages"),
      hr(),
      h4("Trading rule: moving average crossover"),
      checkboxInput("show_signals", "Show Buy / Sell annotations", value = TRUE),
      checkboxInput("rsi_filter", "Filter signals with RSI (no Buy above 70, no Sell below 30)",
                    value = FALSE),
      numericInput("short_ma", "Short moving average window:", value = 20, min = 2, max = 200),
      numericInput("long_ma", "Long moving average window:", value = 50, min = 3, max = 400),
      numericInput("rsi_period", "RSI period:", value = 14, min = 2, max = 100),
      fluidRow(
        column(4, numericInput("macd_short", "MACD short", value = 12, min = 2)),
        column(4, numericInput("macd_long", "MACD long", value = 26, min = 3)),
        column(4, numericInput("macd_signal", "Signal", value = 9, min = 2))
      )
    ),
    mainPanel(
      width = 9,
      plotOutput("stock_chart", height = "640px"),
      h4("Signal summary"),
      textOutput("signal_summary"),
      h4("Most recent Buy and Sell signals"),
      tableOutput("signal_table")
    )
  )
)

server <- function(input, output) {

  # Symbol chosen by the user (a typed symbol overrides the portfolio list)
  chosen_symbol <- reactive({
    typed <- toupper(trimws(input$custom_symbol))
    if (nzchar(typed)) typed else input$symbol
  })

  # Download, resample, compute indicators and signals, then keep the chosen range
  stock_data <- reactive({
    validate(
      need(!is.na(input$short_ma) && !is.na(input$long_ma) && !is.na(input$rsi_period) &&
             !is.na(input$macd_short) && !is.na(input$macd_long) && !is.na(input$macd_signal),
           "Please fill in all the indicator parameters."),
      need(input$short_ma < input$long_ma, "The short moving average must be smaller than the long one."),
      need(input$macd_short < input$macd_long, "MACD short period must be smaller than MACD long period."),
      need(input$date_range[1] < input$date_range[2], "The start date must be before the end date.")
    )

    # Fetch extra history before the start date so long indicators have a warm up
    raw <- withProgress(message = paste("Downloading", chosen_symbol(), "from Yahoo Finance"), {
      fetch_stock(chosen_symbol(), input$date_range[1] - 600, input$date_range[2] + 1)
    })
    validate(need(!is.null(raw),
                  paste0("Could not download data for '", chosen_symbol(),
                         "'. Check the symbol, the dates and your internet connection.")))

    df <- resample_ohlc(raw, input$time_frame)
    df <- add_indicators(df, input$short_ma, input$long_ma, input$rsi_period,
                         input$macd_short, input$macd_long, input$macd_signal)
    df$Signal <- make_signals(df, input$rsi_filter)

    # Filter to the date range selected by the user
    d <- df[df$Date >= input$date_range[1] & df$Date <= input$date_range[2], ]
    validate(need(nrow(d) >= 2, "Not enough data in the selected range."))
    d
  })

  output$stock_chart <- renderPlot({
    d <- stock_data()
    p <- build_chart(d, input$chart_type, input$technical_indicators, input$show_signals,
                     chosen_symbol(), input$time_frame, input$short_ma, input$long_ma)
    print(p)
  })

  output$signal_summary <- renderText({
    d <- stock_data()
    counts <- table(factor(d$Signal, levels = c("Buy", "Sell", "Hold")))
    paste0("Bars: ", nrow(d), "   Buy: ", counts[["Buy"]], "   Sell: ", counts[["Sell"]],
           "   Hold: ", counts[["Hold"]])
  })

  output$signal_table <- renderTable({
    d <- stock_data()
    s <- d[d$Signal != "Hold", c("Date", "Close", "Signal")]
    if (nrow(s) == 0) return(data.frame(Message = "No Buy or Sell signal in this range."))
    s <- tail(s, 10)
    s$Date <- format(s$Date)
    s$Close <- round(s$Close, 2)
    s[nrow(s):1, ]
  })
}

shinyApp(ui, server)
