# =============================================================
# FINAL APP: Portfolio Dashboard with Trading Signals (Clearer)
# =============================================================
library(shiny)
library(ggplot2)
library(quantmod)
library(patchwork)

# Fetch once at startup (wider date range for more signals)
stock_symbol <- "AAPL"
stock_data <- getSymbols(stock_symbol, src = "yahoo",
                         from = "2022-01-01", to = "2023-12-31",
                         auto.assign = FALSE)
colnames(stock_data) <- c("Open", "High", "Low", "Close", "Volume", "Adjusted")

# --- Technical Indicators ---
sma <- function(data, period) {
  n_out <- length(data) - period + 1
  sma_values <- numeric(n_out)
  for (i in 1:n_out) {
    sma_values[i] <- sum(data[i:(i + period - 1)]) / period
  }
  c(rep(NA, period - 1), sma_values)
}

rsi <- function(data, period = 14) {
  diff_values <- diff(data)
  gains <- ifelse(diff_values > 0, diff_values, 0)
  losses <- ifelse(diff_values < 0, abs(diff_values), 0)
  avg_gain <- mean(gains[1:period], na.rm = TRUE)
  avg_loss <- mean(losses[1:period], na.rm = TRUE)
  rsi_values <- rep(NA, length(data))
  for (i in (period + 1):length(data)) {
    avg_gain <- (avg_gain * (period - 1) + gains[i - 1]) / period
    avg_loss <- (avg_loss * (period - 1) + losses[i - 1]) / period
    rs <- avg_gain / avg_loss
    rsi_values[i] <- 100 - (100 / (1 + rs))
  }
  rsi_values
}

ema <- function(data, period) {
  multiplier <- 2 / (period + 1)
  ema_values <- numeric(length(data))
  for (i in 1:length(data)) {
    if (i == 1) {
      ema_values[i] <- data[i]
    } else {
      ema_values[i] <- (data[i] - ema_values[i - 1]) * multiplier + ema_values[i - 1]
    }
  }
  ema_values
}

# --- UI ---
ui <- fluidPage(
  titlePanel("Portfolio Dashboard - AAPL"),
  sidebarLayout(
    sidebarPanel(
      dateRangeInput("date_range", "Select Date Range:",
                     start = "2022-01-01", end = "2023-12-31"),
      selectInput("chart_type", "Chart Type:",
                  choices = c("Line", "Candlestick", "Area")),
      checkboxGroupInput("indicators", "Technical Indicators:",
                         choices = c("Moving Averages", "RSI", "MACD")),
      checkboxInput("show_signals", "Show Buy/Sell Signals", value = TRUE)
    ),
    mainPanel(
      plotOutput("stock_chart", height = "700px")
    )
  )
)

# --- Server ---
server <- function(input, output) {
  output$stock_chart <- renderPlot({
    df <- data.frame(Date = index(stock_data), coredata(stock_data))
    df <- subset(df, Date >= input$date_range[1] & Date <= input$date_range[2])
    
    # Calculate indicators
    df$SMA20 <- sma(df$Close, 20)
    df$SMA50 <- sma(df$Close, 50)
    df$RSI   <- rsi(df$Close, 14)
    
    ema12 <- ema(df$Close, 12)
    ema26 <- ema(df$Close, 26)
    macd_line <- ema12 - ema26
    signal_line <- ema(macd_line, 9)
    df$MACD <- macd_line
    df$Signal <- signal_line
    
    # --- Trading Rules (Crossover) ---
    df$Trade_Signal <- NA
    for (i in 2:nrow(df)) {
      if (!is.na(df$SMA20[i]) && !is.na(df$SMA50[i]) && 
          !is.na(df$SMA20[i-1]) && !is.na(df$SMA50[i-1])) {
        
        if (df$SMA20[i] > df$SMA50[i] && df$SMA20[i-1] <= df$SMA50[i-1]) {
          df$Trade_Signal[i] <- "Buy"
        } else if (df$SMA20[i] < df$SMA50[i] && df$SMA20[i-1] >= df$SMA50[i-1]) {
          df$Trade_Signal[i] <- "Sell"
        }
      }
    }
    signals_df <- df[!is.na(df$Trade_Signal), ]
    
    # --- Price Chart ---
    if (input$chart_type == "Line") {
      p_price <- ggplot(df, aes(x = Date, y = Close)) + geom_line(color = "steelblue")
    } else if (input$chart_type == "Area") {
      p_price <- ggplot(df, aes(x = Date, y = Close)) + geom_area(fill = "steelblue", alpha = 0.5)
    } else {
      p_price <- ggplot(df, aes(x = Date)) +
        geom_linerange(aes(ymin = Low, ymax = High), color = "grey40") +
        geom_rect(aes(xmin = Date - 0.4, xmax = Date + 0.4,
                      ymin = pmin(Open, Close), ymax = pmax(Open, Close),
                      fill = Close > Open), color = "black") +
        scale_fill_manual(values = c("TRUE" = "green3", "FALSE" = "red3"), guide = "none")
    }
    
    # Add SMA lines
    if ("Moving Averages" %in% input$indicators || input$show_signals) {
      p_price <- p_price + 
        geom_line(aes(y = SMA20), color = "orange", size = 1) +
        geom_line(aes(y = SMA50), color = "purple", size = 1)
    }
    
    # Add Trade Annotations
    if (input$show_signals && nrow(signals_df) > 0) {
      p_price <- p_price + 
        geom_text(data = signals_df, 
                  aes(x = Date, y = Close, label = Trade_Signal, color = Trade_Signal),
                  # Push the text further away from the line
                  vjust = ifelse(signals_df$Trade_Signal == "Buy", -2, 3), 
                  size = 6, fontface = "bold") +
        scale_color_manual(values = c("Buy" = "darkgreen", "Sell" = "red"))
    }
    
    p_price <- p_price + labs(x = "", y = "Price (USD)", title = paste(stock_symbol, input$chart_type, "Chart")) +
      theme_minimal() + theme(legend.position = "none")
    
    # --- Stack charts ---
    p_rsi <- NULL
    p_macd <- NULL
    
    if ("RSI" %in% input$indicators) {
      p_rsi <- ggplot(df, aes(x = Date, y = RSI)) + 
        geom_line(color = "darkred") + 
        geom_hline(yintercept = 70, linetype = "dashed", color = "red") +
        geom_hline(yintercept = 30, linetype = "dashed", color = "green") +
        labs(x = "", y = "RSI") + theme_minimal()
    }
    
    if ("MACD" %in% input$indicators) {
      p_macd <- ggplot(df, aes(x = Date)) + 
        geom_line(aes(y = MACD, color = "MACD"), size = 1) +
        geom_line(aes(y = Signal, color = "Signal"), size = 1) +
        scale_color_manual(values = c("MACD" = "blue", "Signal" = "red")) +
        labs(x = "Date", y = "MACD") + theme_minimal() +
        theme(legend.position = "bottom", legend.title = element_blank())
    }
    
    # Combine
    if (is.null(p_rsi) && is.null(p_macd)) {
      p_price
    } else if (!is.null(p_rsi) && is.null(p_macd)) {
      p_price / p_rsi + plot_layout(heights = c(3, 1))
    } else if (is.null(p_rsi) && !is.null(p_macd)) {
      p_price / p_macd + plot_layout(heights = c(3, 1))
    } else {
      p_price / p_rsi / p_macd + plot_layout(heights = c(3, 1, 1))
    }
  })
}

shinyApp(ui, server)