# ===============================================================
# Enhanced Single-file Shiny App:
# Latest Price (getQuote) + Forecast (ARIMA/Prophet) + KPIs +
# Technical Indicators + Auto-refresh + Download
# ===============================================================

# ---- Packages ----
pkgs <- c("shiny", "quantmod", "forecast", "ggplot2", "plotly", "dplyr",
          "shinythemes", "TTR", "lubridate")
inst <- pkgs %in% installed.packages()[, "Package"]
if (any(!inst)) install.packages(pkgs[!inst], dependencies = TRUE)
lapply(pkgs, library, character.only = TRUE)

# prophet is optional (it can be heavy); we'll load only if available
use_prophet_if_installed <- requireNamespace("prophet", quietly = TRUE)
if (use_prophet_if_installed) library(prophet)

# ---- Config / Major Stocks ----
major_stocks <- c("AAPL","MSFT","GOOG","AMZN","TSLA","META","NVDA","NFLX","JPM","BA")

# ---- UI ----
ui <- fluidPage(
  theme = shinytheme("flatly"),
  titlePanel("📈 Live-ish Stock Dashboard — KPIs, Indicators & Forecast"),
  sidebarLayout(
    sidebarPanel(
      selectInput("symbol", "Choose symbol", choices = major_stocks, selected = "AAPL"),
      numericInput("history_days", "History (days)", value = 180, min = 30, max = 365*2, step = 1),
      numericInput("horizon", "Forecast horizon (days)", value = 7, min = 1, max = 180, step = 1),
      radioButtons("method", "Forecast method", choices = c("ARIMA" = "arima",
                                                            "Prophet (if installed)" = "prophet"),
                   selected = "arima"),
      checkboxGroupInput("indicators", "Show indicators", 
                         choices = list("20-day SMA" = "sma20",
                                        "50-day SMA" = "sma50",
                                        "Bollinger Bands" = "bbands")),
      checkboxInput("auto_refresh", "Auto-refresh every 60s", value = TRUE),
      actionButton("refresh", "🔄 Force refresh"),
      hr(),
      downloadButton("download_all", "⬇️ Download (history + forecast)"),
      br(), br(),
      p("Note: Latest price comes from getQuote (may be delayed)."),
      p("Prophet support is optional; it must be installed on your system to use.")
    ),
    mainPanel(
      h3(textOutput("title")),
      fluidRow(
        column(3, wellPanel(h5("Latest Price (as-of)"), h4(textOutput("kpi_latest")), textOutput("kpi_latest_time"))),
        column(3, wellPanel(h5("Last Close"), h4(textOutput("kpi_close")), textOutput("kpi_close_date"))),
        column(3, wellPanel(h5("Daily Change %"), h4(textOutput("kpi_change")))),
        column(3, wellPanel(h5("Forecast (horizon)"), h4(textOutput("kpi_forecast")), 
                            textOutput("kpi_forecast_interval")))
      ),
      tabsetPanel(
        tabPanel("Price & Indicators", plotlyOutput("pricePlot", height = "450px")),
        tabPanel("Forecast", plotlyOutput("forecastPlot", height = "450px")),
        tabPanel("Model Summary", verbatimTextOutput("modelSummary"))
      ),
      br(),
      p("Built as single-file Shiny app — free data sources may be delayed.")
    )
  )
)

# ---- Server ----
server <- function(input, output, session) {
  # reactive timer for auto refresh
  autoTimer <- reactiveTimer(60000)  # 60 seconds
  
  # reactive trigger: either autoTimer or manual refresh button
  refresh_trigger <- reactive({
    if (input$auto_refresh) autoTimer()
    input$refresh
    # return a value to depend on
    Sys.time()
  })
  
  # Reactive: fetch historical OHLC (quantmod::getSymbols) and latest quote
  stock_raw <- reactive({
    refresh_trigger()  # depend on refresh mechanism
    
    symbol <- toupper(input$symbol)
    hist_days <- as.integer(input$history_days)
    from_date <- Sys.Date() - hist_days
    
    # fetch historical daily data
    tryCatch({
      ohlc <- suppressWarnings(getSymbols(symbol, src = "yahoo", from = from_date, to = Sys.Date(), auto.assign = FALSE))
    }, error = function(e) {
      showNotification(paste("Error fetching historical data:", e$message), type = "error")
      return(NULL)
    })
    
    # get latest quote (getQuote) - may be near-real-time or delayed depending on source
    q <- tryCatch({
      getQuote(symbol, src = "yahoo")
    }, error = function(e) {
      # fallback: use last close
      data.frame(Symbol = symbol, Last = as.numeric(last(Cl(ohlc))), TradeTime = Sys.time(), stringsAsFactors = FALSE)
    })
    
    # normalize quote: try to extract Last and timestamp if available
    latest_price <- NA_real_; latest_time <- NA
    if (!is.null(q)) {
      # getQuote returns various column names depending on source; try common ones
      if ("Last" %in% colnames(q)) latest_price <- as.numeric(q$Last)
      else if ("Last Trade (Price Only)" %in% colnames(q)) latest_price <- as.numeric(q[, "Last Trade (Price Only)"])
      else {
        # try to find numeric column
        numeric_cols <- sapply(q, is.numeric)
        if (any(numeric_cols)) latest_price <- as.numeric(q[, which(numeric_cols)[1]])
      }
      # timestamp column heuristics
      time_cols <- c("Trade Time", "Last Trade Time", "LastTradeTime", "TradeTime")
      tc <- intersect(time_cols, colnames(q))
      if (length(tc) > 0) latest_time <- as.character(q[, tc[1]])
      else latest_time <- as.character(Sys.time())
    }
    
    list(ohlc = ohlc, latest_price = latest_price, latest_time = latest_time)
  })
  
  # prepare series and indicators dataframe
  series_df <- reactive({
    raw <- stock_raw()
    req(raw$ohlc)
    df <- data.frame(Date = index(raw$ohlc), coredata(raw$ohlc))
    # keep Close as numeric Close (column name depends)
    close_col <- grep("Close", colnames(df), ignore.case = TRUE, value = TRUE)[1]
    df <- df %>% rename(Close = all_of(close_col))
    df$Close <- as.numeric(df$Close)
    
    # indicators
    if ("sma20" %in% input$indicators) df$SMA20 <- TTR::SMA(df$Close, n = 20)
    if ("sma50" %in% input$indicators) df$SMA50 <- TTR::SMA(df$Close, n = 50)
    if ("bbands" %in% input$indicators) {
      bb <- TTR::BBands(df$Close, n = 20)
      df$BBup <- bb$up; df$BBdn <- bb$dn; df$BBm <- bb$mavg
    }
    df
  })
  
  # KPI: latest price, last close, change %, forecast result (computed below)
  output$title <- renderText({ paste("Symbol:", toupper(input$symbol)) })
  
  output$kpi_latest <- renderText({
    raw <- stock_raw()
    lp <- raw$latest_price
    if (is.na(lp)) {
      # fallback to last close
      close <- tail(series_df()$Close, 1)
      lp <- close
    }
    paste0("$", formatC(lp, format = "f", digits = 2))
  })
  output$kpi_latest_time <- renderText({
    raw <- stock_raw()
    paste("as of:", raw$latest_time)
  })
  output$kpi_close <- renderText({
    close <- tail(series_df()$Close, 1)
    paste0("$", formatC(close, format = "f", digits = 2))
  })
  output$kpi_close_date <- renderText({
    d <- tail(series_df()$Date, 1)
    paste("date:", as.character(as.Date(d)))
  })
  output$kpi_change <- renderText({
    s <- series_df()
    n <- nrow(s)
    if (n >= 2) {
      latest <- s$Close[n]
      prev <- s$Close[n-1]
      ch <- (latest - prev)/prev * 100
      paste0(ifelse(ch >= 0, "+", ""), formatC(ch, digits = 2, format = "f"), "%")
    } else "N/A"
  })
  
  # Forecast reactive: returns forecast object (with df for plotting)
  forecast_result <- reactive({
    s <- series_df()
    req(s)
    close_ts <- ts(s$Close, frequency = 365)  # daily-ish series
    
    method <- input$method
    h <- as.integer(input$horizon)
    
    if (method == "arima") {
      fit <- tryCatch(auto.arima(close_ts), error = function(e) NULL)
      if (is.null(fit)) return(list(method="arima", error="ARIMA fit failed"))
      f <- forecast(fit, h = h, level = c(80, 95))
      # convert to tibble for plotting
      fc_dates <- (max(as.Date(s$Date)) + seq_len(h))
      fc_df <- data.frame(Date = fc_dates,
                          Mean = as.numeric(f$mean),
                          Lo80 = as.numeric(f$lower[,1]),
                          Hi80 = as.numeric(f$upper[,1]),
                          Lo95 = as.numeric(f$lower[,2]),
                          Hi95 = as.numeric(f$upper[,2]))
      list(method = "arima", fit = fit, forecast = f, df = fc_df)
    } else if (method == "prophet") {
      if (!use_prophet_if_installed) return(list(method="prophet", error="prophet not installed"))
      # prepare prophet df
      df_prop <- data.frame(ds = as.Date(s$Date), y = as.numeric(s$Close))
      m <- tryCatch(prophet::prophet(df_prop, yearly.seasonality = TRUE, weekly.seasonality = TRUE, daily.seasonality = FALSE),
                    error = function(e) NULL)
      if (is.null(m)) return(list(method="prophet", error="prophet fit failed"))
      future <- prophet::make_future_dataframe(m, periods = h)
      p <- prophet::predict(m, future)
      pfc <- tail(p, h)
      fc_dates <- as.Date(pfc$ds)
      fc_df <- data.frame(Date = fc_dates,
                          Mean = pfc$yhat,
                          Lo95 = pfc$yhat_lower,
                          Hi95 = pfc$yhat_upper)
      # no 80% from prophet directly; use 95% only
      list(method = "prophet", fit = m, forecast = p, df = fc_df)
    } else {
      list(error = "unknown method")
    }
  })
  
  # Render model summary text
  output$modelSummary <- renderPrint({
    fr <- forecast_result()
    if (!is.null(fr$error)) {
      cat("Forecast error:", fr$error, "\n")
      return()
    }
    if (fr$method == "arima") {
      print(summary(fr$fit))
    } else if (fr$method == "prophet") {
      cat("Prophet model fitted. Final components:\n")
      print(tail(fr$forecast[, c("ds","yhat","yhat_lower","yhat_upper")], 6))
    }
  })
  
  # Forecast KPI: mean and interval (last horizon day)
  output$kpi_forecast <- renderText({
    fr <- forecast_result()
    if (!is.null(fr$error)) return("N/A")
    fc_df <- fr$df
    last_row <- tail(fc_df, 1)
    paste0("$", formatC(last_row$Mean, digits = 2, format = "f"))
  })
  output$kpi_forecast_interval <- renderText({
    fr <- forecast_result()
    if (!is.null(fr$error)) return("")
    fc_df <- fr$df
    last_row <- tail(fc_df, 1)
    if ("Lo95" %in% names(last_row) & "Hi95" %in% names(last_row)) {
      paste0("95% CI: $", formatC(last_row$Lo95, format="f", digits=2),
             " — $", formatC(last_row$Hi95, format="f", digits=2))
    } else ""
  })
  
  # Price plot with indicators
  output$pricePlot <- renderPlotly({
    s <- series_df()
    req(nrow(s) > 0)
    p <- ggplot(s, aes(x = as.Date(Date), y = Close)) +
      geom_line(size = 1) +
      labs(title = paste("Historical Close -", toupper(input$symbol)),
           x = "Date", y = "Close (USD)") +
      theme_minimal(base_size = 14)
    if ("sma20" %in% input$indicators) p <- p + geom_line(aes(y = SMA20), color = "orange", linetype = "dashed")
    if ("sma50" %in% input$indicators) p <- p + geom_line(aes(y = SMA50), color = "red", linetype = "dotted")
    if ("bbands" %in% input$indicators && all(c("BBup","BBdn") %in% colnames(s))) {
      p <- p + geom_ribbon(aes(ymin = BBdn, ymax = BBup), fill = "grey", alpha = 0.2)
    }
    ggplotly(p, tooltip = c("x", "y"))
  })
  
  # Forecast plot
  output$forecastPlot <- renderPlotly({
    s <- series_df()
    fr <- forecast_result()
    req(nrow(s) > 0)
    # historical last segment
    hist_plot_df <- data.frame(Date = as.Date(s$Date), Close = s$Close)
    p <- ggplot() +
      geom_line(data = hist_plot_df, aes(x = Date, y = Close), size = 1, color = "steelblue") +
      labs(x = "Date", y = "Price (USD)", title = paste("Forecast -", toupper(input$symbol))) +
      theme_minimal(base_size = 14)
    if (!is.null(fr$error)) {
      p <- p + annotate("text", x = mean(hist_plot_df$Date), y = max(hist_plot_df$Close, na.rm = TRUE),
                        label = paste("Forecast error:", fr$error), color = "red")
      return(ggplotly(p))
    }
    
    fc_df <- fr$df
    # if Prophet: df may not have Lo80/Hi80; handle robustly
    if ("Lo95" %in% names(fc_df) && "Hi95" %in% names(fc_df)) {
      p <- p +
        geom_ribbon(data = fc_df, aes(x = as.Date(Date), ymin = Lo95, ymax = Hi95), fill = "orange", alpha = 0.15) +
        geom_line(data = fc_df, aes(x = as.Date(Date), y = Mean), color = "orange", size = 1)
    } else {
      p <- p + geom_line(data = fc_df, aes(x = as.Date(Date), y = Mean), color = "orange", size = 1)
    }
    # combine
    ggplotly(p)
  })
  
  # Download handler: history + KPIs + forecast
  output$download_all <- downloadHandler(
    filename = function() {
      paste0(toupper(input$symbol), "_history_forecast_", Sys.Date(), ".csv")
    },
    content = function(file) {
      s <- series_df()
      fr <- forecast_result()
      # historical
      hist_df <- data.frame(Date = as.Date(s$Date), Close = s$Close)
      # latest price row
      raw <- stock_raw()
      latest_row <- data.frame(Date = as.Date(raw$latest_time), Close = as.numeric(raw$latest_price))
      # forecast
      fc_df <- if (is.null(fr$error)) {
        df <- fr$df
        # ensure columns: Date, Mean, Lo95, Hi95 (may or may not have Lo80/Hi80)
        common <- data.frame(Date = as.Date(df$Date), Mean = df$Mean)
        if ("Lo95" %in% names(df)) {
          common$Lo95 <- df$Lo95; common$Hi95 <- df$Hi95
        } else {
          common$Lo95 <- NA; common$Hi95 <- NA
        }
        common
      } else {
        data.frame()
      }
      out <- bind_rows(
        data.frame(Type = "history", hist_df),
        data.frame(Type = "latest", latest_row),
        data.frame(Type = "forecast", fc_df)
      )
      write.csv(out, file, row.names = FALSE)
    }
  )
}

# ---- Run App ----
shinyApp(ui, server)

  