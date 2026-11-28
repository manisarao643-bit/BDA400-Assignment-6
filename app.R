# BDA400 - Assignment 6
# Technical Analysis using R: Visualization Phase
# Student: Gagandeep Singh

# ------------------------------ 1. Packages ------------------------------
required_packages <- c("shiny", "ggplot2", "quantmod", "TTR", "dplyr", "DT")
missing_packages <- required_packages[!vapply(required_packages, requireNamespace,
                                               logical(1), quietly = TRUE)]
if (length(missing_packages) > 0) {
  install.packages(missing_packages, repos = "https://cloud.r-project.org")
}

library(shiny)
library(ggplot2)
library(quantmod)
library(TTR)
library(dplyr)
library(DT)

# ------------------------------ 2. Data collection ------------------------------
# Yahoo Finance is the primary data source. Errors and empty results are handled
# so that an invalid ticker or unavailable date range does not crash the app.
fetch_stock_data <- function(symbol, from, to) {
  tryCatch({
    x <- suppressWarnings(
      getSymbols(Symbols = symbol, src = "yahoo",
                 from = as.Date(from), to = as.Date(to) + 1,
                 auto.assign = FALSE, warnings = FALSE)
    )
    if (is.null(x) || NROW(x) == 0) stop("Yahoo Finance returned no observations.")
    x <- na.omit(x)
    if (NROW(x) == 0) stop("The selected range contains no complete observations.")
    x
  }, error = function(e) {
    stop(paste("Could not retrieve", symbol, "from Yahoo Finance:", conditionMessage(e)),
         call. = FALSE)
  })
}

# Convert quantmod OHLC data into a regular data frame.
to_stock_frame <- function(x) {
  data.frame(
    Date = as.Date(index(x)),
    Open = as.numeric(Op(x)),
    High = as.numeric(Hi(x)),
    Low = as.numeric(Lo(x)),
    Close = as.numeric(Cl(x)),
    Volume = as.numeric(Vo(x))
  ) |>
    filter(is.finite(Close), is.finite(Open), is.finite(High),
           is.finite(Low), is.finite(Volume)) |>
    arrange(Date)
}

# ------------------------------ 3. Aggregation and indicators ------------------------------
aggregate_frame <- function(df, timeframe) {
  if (timeframe == "Daily") return(df)
  period <- if (timeframe == "Weekly") "weeks" else "months"
  df |>
    mutate(Period = as.Date(cut(Date, breaks = period))) |>
    group_by(Period) |>
    summarise(
      Date = max(Date),
      Open = first(Open),
      High = max(High),
      Low = min(Low),
      Close = last(Close),
      Volume = sum(Volume, na.rm = TRUE),
      .groups = "drop"
    ) |>
    select(-Period) |>
    arrange(Date)
}

add_indicators <- function(df, short_n, long_n) {
  close <- df$Close
  df$SMA_Short <- as.numeric(SMA(close, n = short_n))
  df$SMA_Long <- as.numeric(SMA(close, n = long_n))
  df$RSI <- as.numeric(RSI(close, n = 14))
  macd_values <- MACD(close, nFast = 12, nSlow = 26, nSig = 9,
                      maType = "EMA", percent = FALSE)
  df$MACD <- as.numeric(macd_values[, 1])
  df$MACD_Signal <- as.numeric(macd_values[, 2])
  df$MACD_Hist <- df$MACD - df$MACD_Signal

  # A signal is produced only when the short and long averages cross.
  previous_short <- dplyr::lag(df$SMA_Short)
  previous_long <- dplyr::lag(df$SMA_Long)
  df$Signal <- "Hold"
  buy <- !is.na(previous_short) & !is.na(previous_long) &
    !is.na(df$SMA_Short) & !is.na(df$SMA_Long) &
    previous_short <= previous_long & df$SMA_Short > df$SMA_Long
  sell <- !is.na(previous_short) & !is.na(previous_long) &
    !is.na(df$SMA_Short) & !is.na(df$SMA_Long) &
    previous_short >= previous_long & df$SMA_Short < df$SMA_Long
  df$Signal[buy] <- "Buy"
  df$Signal[sell] <- "Sell"
  df
}

# ------------------------------ 4. User interface ------------------------------
ui <- fluidPage(
  titlePanel("Interactive Portfolio Technical Analysis Dashboard"),
  sidebarLayout(
    sidebarPanel(
      textInput("symbol", "Yahoo Finance ticker", value = "AAPL"),
      dateRangeInput("dates", "Select date range",
                     start = Sys.Date() - 365, end = Sys.Date(),
                     max = Sys.Date()),
      selectInput("timeframe", "Time frame",
                  choices = c("Daily", "Weekly", "Monthly"), selected = "Daily"),
      selectInput("chart_type", "Price chart type",
                  choices = c("Line", "Area", "Candlestick"), selected = "Candlestick"),
      numericInput("short_ma", "Short moving average (periods)",
                   value = 20, min = 2, max = 200, step = 1),
      numericInput("long_ma", "Long moving average (periods)",
                   value = 50, min = 3, max = 300, step = 1),
      checkboxGroupInput("indicators", "Technical indicators to display",
                         choices = c("Moving Averages", "RSI", "MACD"),
                         selected = c("Moving Averages", "RSI", "MACD")),
      checkboxInput("show_signals", "Show Buy / Sell annotations", value = TRUE),
      actionButton("refresh", "Fetch / refresh data", class = "btn-primary"),
      helpText("Data source: Yahoo Finance via quantmod.")
    ),
    mainPanel(
      h4(textOutput("status")),
      plotOutput("price_chart", height = "440px"),
      conditionalPanel(
        condition = "input.indicators.includes('RSI')",
        h4("Relative Strength Index (14)"),
        plotOutput("rsi_chart", height = "220px")
      ),
      conditionalPanel(
        condition = "input.indicators.includes('MACD')",
        h4("Moving Average Convergence Divergence (12, 26, 9)"),
        plotOutput("macd_chart", height = "220px")
      ),
      h4("Latest trading signals"),
      DTOutput("signals_table")
    )
  )
)

# ------------------------------ 5. Server and visualization ------------------------------
server <- function(input, output, session) {
  stock_data <- eventReactive(input$refresh, {
    req(input$symbol, input$dates)
    validate(need(input$dates[1] <= input$dates[2],
                   "The start date must be on or before the end date."))
    raw <- fetch_stock_data(toupper(trimws(input$symbol)),
                            input$dates[1], input$dates[2])
    frame <- to_stock_frame(raw)
    validate(need(nrow(frame) > 0, "No usable stock observations were found."))
    frame
  }, ignoreNULL = FALSE)

  prepared_data <- reactive({
    df <- stock_data()
    df <- aggregate_frame(df, input$timeframe)
    validate(need(nrow(df) > 0, "No data is available for this time frame."))
    validate(need(input$short_ma < input$long_ma,
                  "The short moving-average period must be smaller than the long period."))
    add_indicators(df, input$short_ma, input$long_ma)
  })

  output$status <- renderText({
    df <- prepared_data()
    paste("Ticker:", toupper(input$symbol), "| Observations:", nrow(df),
          "| Latest close:", round(tail(df$Close, 1), 2))
  })

  output$price_chart <- renderPlot({
    df <- prepared_data()
    p <- ggplot(df, aes(x = Date)) +
      labs(title = paste(toupper(input$symbol), "stock price"),
           x = "Date", y = "Price (USD)") +
      theme_minimal(base_size = 12) +
      theme(plot.title = element_text(face = "bold"))

    if (input$chart_type == "Line") {
      p <- p + geom_line(aes(y = Close), linewidth = 0.7, color = "#1769AA")
    } else if (input$chart_type == "Area") {
      p <- p + geom_area(aes(y = Close), fill = "#78A9D1", alpha = 0.45) +
        geom_line(aes(y = Close), linewidth = 0.5, color = "#1769AA")
    } else {
      candle_width <- max(0.5, as.numeric(diff(range(df$Date))) / max(nrow(df), 1) * 0.55)
      p <- p +
        geom_segment(aes(xend = Date, y = Low, yend = High),
                     color = "grey35", linewidth = 0.45) +
        geom_rect(aes(xmin = Date - candle_width, xmax = Date + candle_width,
                      ymin = pmin(Open, Close), ymax = pmax(Open, Close),
                      fill = Close >= Open),
                  color = "grey25", linewidth = 0.25) +
        scale_fill_manual(values = c("TRUE" = "#159D72", "FALSE" = "#D9534F"),
                          guide = "none")
    }

    if ("Moving Averages" %in% input$indicators) {
      p <- p +
        geom_line(aes(y = SMA_Short), color = "#E69F00",
                  linewidth = 0.65, na.rm = TRUE) +
        geom_line(aes(y = SMA_Long), color = "#8E44AD",
                  linewidth = 0.65, na.rm = TRUE)
    }

    if (isTRUE(input$show_signals)) {
      signal_rows <- df |> filter(Signal %in% c("Buy", "Sell"))
      if (nrow(signal_rows) > 0) {
        p <- p + geom_point(data = signal_rows,
                            aes(y = Close, color = Signal, shape = Signal),
                            size = 3, inherit.aes = TRUE) +
          scale_color_manual(values = c("Buy" = "#159D72", "Sell" = "#D9534F"))
      }
    }
    p
  })

  output$rsi_chart <- renderPlot({
    req("RSI" %in% input$indicators)
    df <- prepared_data()
    ggplot(df, aes(Date, RSI)) +
      geom_line(color = "#1769AA", linewidth = 0.65, na.rm = TRUE) +
      geom_hline(yintercept = c(30, 70), linetype = "dashed",
                 color = "#D9534F") +
      coord_cartesian(ylim = c(0, 100)) +
      labs(x = "Date", y = "RSI", title = "RSI: oversold 30 / overbought 70") +
      theme_minimal()
  })

  output$macd_chart <- renderPlot({
    req("MACD" %in% input$indicators)
    df <- prepared_data()
    ggplot(df, aes(Date)) +
      geom_col(aes(y = MACD_Hist), fill = "#9AA7B2", alpha = 0.65) +
      geom_line(aes(y = MACD), color = "#1769AA", linewidth = 0.65,
                na.rm = TRUE) +
      geom_line(aes(y = MACD_Signal), color = "#E69F00", linewidth = 0.65,
                na.rm = TRUE) +
      labs(x = "Date", y = "MACD", title = "MACD and signal line") +
      theme_minimal()
  })

  output$signals_table <- renderDT({
    df <- prepared_data()
    latest <- df |>
      filter(Signal %in% c("Buy", "Sell")) |>
      arrange(desc(Date)) |>
      select(Date, Close, SMA_Short, SMA_Long, Signal) |>
      head(10)
    if (nrow(latest) == 0) {
      latest <- data.frame(Message = "No Buy/Sell crossover signals in the selected range.")
    }
    datatable(latest, rownames = FALSE, options = list(pageLength = 5, searching = FALSE))
  })
}

# ------------------------------ 6. Launch application ------------------------------
shinyApp(ui = ui, server = server)
