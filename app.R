library(shiny)
library(shinydashboard)
library(dygraphs)
library(xts)
library(ggplot2)
library(dplyr)
library(lubridate)
library(readr)
library(tidyr)
library(rmarkdown)
library(knitr)

DATA_URL <- "https://www.cryptodatadownload.com/cdd/Bitstamp_BTCUSD_1h.csv"
RDS_FILE <- "btc_aed_data.rds"

download_btc_data <- function() {
  raw <- read_csv(DATA_URL, skip = 1, show_col_types = FALSE)
  colnames(raw) <- c("unix", "date", "symbol", "open", "high", "low", "close", "VolumeBTC", "VolumeUSD")
  df <- raw %>%
    mutate(
      date = parse_date_time(date, orders = c("Ymd HMS", "Ymd"), tz = "UTC"),
      price = (open + high + low + close) / 4
    ) %>%
    filter(!is.na(date)) %>%
    select(date, open, high, low, close, price, VolumeBTC, VolumeUSD) %>%
    arrange(date) %>%
    mutate(
      return = (price - lag(price)) / lag(price),
      log_return = log(price) - log(lag(price))
    )
  saveRDS(df, RDS_FILE)
  df
}

load_btc_data <- function() {
  if (file.exists(RDS_FILE)) {
    df <- readRDS(RDS_FILE)
    if ("date" %in% names(df)) df <- df %>% filter(!is.na(date))
    df
  } else {
    data.frame()
  }
}

cols_btc <- c("BTC" = "#f7931a")
col_neg <- "#e74c3c"
col_pos <- "#2ecc71"

ui <- dashboardPage(
  dashboardHeader(title = "BTC AED"),
  dashboardSidebar(
    width = 280,
    br(),
    div(style = "padding: 0 15px;",
      actionButton("update", "Download / Update Data",
        icon = icon("cloud-download-alt"),
        class = "btn-warning btn-block",
        style = "margin-bottom: 10px;"
      ),
      br(),
      conditionalPanel(
        condition = "output.data_loaded",
        downloadButton("download_csv", "Download CSV",
          class = "btn-success btn-block",
          style = "margin-bottom: 10px;"
        ),
        actionButton("report", "Generate PDF Report",
          icon = icon("file-pdf"),
          class = "btn-info btn-block",
          style = "margin-bottom: 10px;"
        ),
        br(),
        infoBoxOutput("info_rows", width = 12),
        infoBoxOutput("info_date_range", width = 12),
        infoBoxOutput("info_last_price", width = 12)
      )
    )
  ),
  dashboardBody(
    tags$head(tags$style(HTML("
      .small-box { margin-bottom: 10px; }
    "))),
    tabBox(
      width = 12,
      tabPanel("Price Chart",
        br(),
        fluidRow(
          column(3,
            dateRangeInput("chart_range", "Date range",
              start = NULL, end = NULL,
              min = NULL, max = NULL)
          ),
          column(9,
            checkboxGroupInput("chart_series", "Series",
              choices = c("Price" = "price", "Open" = "open",
                          "High" = "high", "Low" = "low", "Close" = "close"),
              selected = "price", inline = TRUE)
          )
        ),
        dygraphOutput("price_chart", height = "450px"),
        br(),
        plotOutput("price_log_chart", height = "300px")
      ),
      tabPanel("EDA",
        br(),
        fluidRow(
          tabBox(width = 12,
            tabPanel("Summary",
              br(),
              verbatimTextOutput("summary_stats"),
              br(),
              fluidRow(
                column(6, plotOutput("hist_price", height = "300px")),
                column(6, plotOutput("hist_return", height = "300px"))
              )
            ),
            tabPanel("Time Decomposition",
              br(),
              fluidRow(
                column(6, plotOutput("price_by_year", height = "300px")),
                column(6, plotOutput("price_by_month", height = "300px"))
              ),
              br(),
              fluidRow(
                column(6, plotOutput("weekday_pattern", height = "300px")),
                column(6, plotOutput("hour_pattern", height = "300px"))
              )
            ),
            tabPanel("Volatility",
              br(),
              fluidRow(
                column(6, plotOutput("rolling_vol", height = "300px")),
                column(6, plotOutput("vol_by_year", height = "300px"))
              ),
              br(),
              plotOutput("price_bands", height = "300px")
            ),
            tabPanel("Volume",
              br(),
              fluidRow(
                column(6, plotOutput("volume_chart", height = "300px")),
                column(6, plotOutput("price_vs_volume", height = "300px"))
              )
            )
          )
        )
      ),
      tabPanel("Insights",
        br(),
        uiOutput("insights_content")
      )
    )
  )
)

server <- function(input, output, session) {

  data <- reactiveVal(load_btc_data())

  output$data_loaded <- reactive({
    nrow(data()) > 0
  })
  outputOptions(output, "data_loaded", suspendWhenHidden = FALSE)

  observeEvent(input$update, {
    showNotification("Downloading BTC hourly data...", type = "default", duration = 3)
    df <- download_btc_data()
    data(df)
    showNotification(paste("Done —", nrow(df), "records loaded."), type = "default", duration = 5)
  })

  observe({
    df <- data()
    req(nrow(df) > 0)
    updateDateRangeInput(session, "chart_range",
      start = min(df$date), end = max(df$date),
      min = min(df$date), max = max(df$date))
  })

  output$info_rows <- renderInfoBox({
    req(nrow(data()) > 0)
    infoBox("Records", formatC(nrow(data()), big.mark = ","),
      icon = icon("database"), color = "blue", fill = TRUE)
  })

  output$info_date_range <- renderInfoBox({
    req(nrow(data()) > 0)
    infoBox("Period",
      paste(format(min(data()$date), "%Y-%m-%d"), "→",
            format(max(data()$date), "%Y-%m-%d")),
      icon = icon("calendar"), color = "green", fill = TRUE)
  })

  output$info_last_price <- renderInfoBox({
    req(nrow(data()) > 0)
    df <- data()
    last <- df %>% slice_max(date, n = 1)
    infoBox("Last Price", paste0("$", formatC(last$price[1], format = "f", big.mark = ",", digits = 2)),
      icon = icon("bitcoin"), color = "yellow", fill = TRUE)
  })

  chart_data <- reactive({
    req(nrow(data()) > 0)
    df <- data()
    if (!is.null(input$chart_range)) {
      df <- df %>% filter(date >= input$chart_range[1], date <= input$chart_range[2])
    }
    cols <- input$chart_series
    if (length(cols) == 0) return(NULL)
    xts(df[, cols, drop = FALSE], order.by = df$date)
  })

  output$price_chart <- renderDygraph({
    x <- chart_data()
    req(x)
    dygraph(x, main = "Bitcoin Hourly Price") %>%
      dySeries("price", label = "Price", color = "#f7931a") %>%
      dyRangeSelector(height = 30) %>%
      dyOptions(colors = RColorBrewer::brewer.pal(5, "Set1"),
                strokeWidth = 1.5, fillGraph = length(input$chart_series) == 1 && "price" %in% input$chart_series) %>%
      dyAxis("y", label = "USD") %>%
      dyLegend(width = 300)
  })

  output$price_log_chart <- renderPlot({
    req(nrow(data()) > 0)
    df <- data()
    if (!is.null(input$chart_range)) {
      df <- df %>% filter(date >= input$chart_range[1], date <= input$chart_range[2])
    }
    ggplot(df, aes(x = date, y = price)) +
      geom_line(color = "#f7931a", size = 0.4, alpha = 0.7) +
      scale_y_log10(labels = scales::dollar_format()) +
      labs(title = "Bitcoin Price (log scale)", x = NULL, y = "Price (USD)") +
      theme_minimal()
  })

  output$summary_stats <- renderPrint({
    req(nrow(data()) > 0)
    df <- data()
    cat("=== BTC Hourly Data Summary ===\n\n")
    cat(sprintf("Records:     %s\n", formatC(nrow(df), big.mark = ",")))
    cat(sprintf("Period:      %s to %s\n", min(df$date), max(df$date)))
    cat(sprintf("Years:       %d\n", year(max(df$date)) - year(min(df$date))))
    cat("\n--- Price (USD) ---\n")
    cat(sprintf("Mean:     $ %.2f\n", mean(df$price, na.rm = TRUE)))
    cat(sprintf("Median:   $ %.2f\n", median(df$price, na.rm = TRUE)))
    cat(sprintf("Min:      $ %.2f\n", min(df$price, na.rm = TRUE)))
    cat(sprintf("Max:      $ %.2f\n", max(df$price, na.rm = TRUE)))
    cat(sprintf("SD:       $ %.2f\n", sd(df$price, na.rm = TRUE)))
    cat(sprintf("Q1:       $ %.2f\n", quantile(df$price, 0.25, na.rm = TRUE)))
    cat(sprintf("Q3:       $ %.2f\n", quantile(df$price, 0.75, na.rm = TRUE)))
    cat("\n--- Hourly Returns ---\n")
    r <- df$return[!is.na(df$return)]
    cat(sprintf("Mean:     %.6f\n", mean(r)))
    cat(sprintf("SD:       %.6f\n", sd(r)))
    cat(sprintf("Min:      %.4f\n", min(r)))
    cat(sprintf("Max:      %.4f\n", max(r)))
    cat(sprintf("Positive: %.1f%%\n", mean(r > 0) * 100))
    cat(sprintf("Negative: %.1f%%\n", mean(r < 0) * 100))
    cat("\n--- Volume (USD) ---\n")
    cat(sprintf("Mean:     $ %s\n", formatC(mean(df$VolumeUSD, na.rm = TRUE), big.mark = ",", format = "f", digits = 0)))
    cat(sprintf("Median:   $ %s\n", formatC(median(df$VolumeUSD, na.rm = TRUE), big.mark = ",", format = "f", digits = 0)))
  })

  output$hist_price <- renderPlot({
    req(nrow(data()) > 0)
    df <- data()
    ggplot(df, aes(x = price)) +
      geom_histogram(bins = 80, fill = "#f7931a", alpha = 0.8, color = "white") +
      scale_x_log10(labels = scales::dollar_format()) +
      labs(title = "Price Distribution (log scale)", x = "Price (USD)", y = "Frequency") +
      theme_minimal()
  })

  output$hist_return <- renderPlot({
    req(nrow(data()) > 0)
    df <- data() %>% filter(!is.na(return))
    ggplot(df, aes(x = return)) +
      geom_histogram(bins = 100, fill = "#3498db", alpha = 0.8, color = "white") +
      labs(title = "Hourly Return Distribution", x = "Return", y = "Frequency") +
      theme_minimal()
  })

  output$price_by_year <- renderPlot({
    req(nrow(data()) > 0)
    df <- data() %>% mutate(year = factor(year(date)))
    ggplot(df, aes(x = year, y = price, fill = year)) +
      geom_boxplot(alpha = 0.7, outlier.size = 0.5, show.legend = FALSE) +
      scale_y_log10(labels = scales::dollar_format()) +
      labs(title = "Price Distribution by Year", x = NULL, y = "Price (USD)") +
      theme_minimal() +
      theme(axis.text.x = element_text(angle = 45, hjust = 1))
  })

  output$price_by_month <- renderPlot({
    req(nrow(data()) > 0)
    df <- data() %>% mutate(month = factor(month(date, label = TRUE)))
    ggplot(df, aes(x = month, y = price)) +
      geom_boxplot(fill = "#f7931a", alpha = 0.6, outlier.size = 0.3) +
      scale_y_log10(labels = scales::dollar_format()) +
      labs(title = "Price Distribution by Month", x = NULL, y = "Price (USD)") +
      theme_minimal()
  })

  output$weekday_pattern <- renderPlot({
    req(nrow(data()) > 0)
    df <- data() %>%
      mutate(dow = factor(wday(date, label = TRUE, week_start = 1))) %>%
      group_by(dow) %>%
      summarise(avg_price = mean(price, na.rm = TRUE), .groups = "drop")
    ggplot(df, aes(x = dow, y = avg_price, fill = dow)) +
      geom_col(alpha = 0.7, show.legend = FALSE) +
      scale_fill_brewer(palette = "Set2") +
      labs(title = "Average Price by Day of Week", x = NULL, y = "Avg Price (USD)") +
      theme_minimal()
  })

  output$hour_pattern <- renderPlot({
    req(nrow(data()) > 0)
    df <- data() %>%
      mutate(hour = factor(hour(date))) %>%
      group_by(hour) %>%
      summarise(avg_price = mean(price, na.rm = TRUE), .groups = "drop")
    ggplot(df, aes(x = hour, y = avg_price, group = 1)) +
      geom_line(color = "#f7931a", size = 1) +
      geom_point(color = "#f7931a", size = 2) +
      labs(title = "Average Price by Hour of Day (UTC)", x = "Hour", y = "Avg Price (USD)") +
      theme_minimal()
  })

  output$rolling_vol <- renderPlot({
    req(nrow(data()) > 0)
    df <- data() %>%
      filter(!is.na(return)) %>%
      mutate(vol_30d = zoo::rollapply(return, 720, sd, fill = NA, align = "right"),
             vol_7d = zoo::rollapply(return, 168, sd, fill = NA, align = "right"))
    ggplot(df, aes(x = date)) +
      geom_line(aes(y = vol_30d, color = "30-day"), size = 0.6) +
      geom_line(aes(y = vol_7d, color = "7-day"), size = 0.4, alpha = 0.7) +
      scale_color_manual(values = c("30-day" = "#e74c3c", "7-day" = "#3498db")) +
      labs(title = "Rolling Volatility (Hourly Returns SD)", x = NULL,
           y = "Volatility", color = NULL) +
      theme_minimal() +
      theme(legend.position = "bottom")
  })

  output$vol_by_year <- renderPlot({
    req(nrow(data()) > 0)
    df <- data() %>%
      filter(!is.na(return)) %>%
      mutate(year = factor(year(date))) %>%
      group_by(year) %>%
      summarise(vol = sd(return, na.rm = TRUE), .groups = "drop")
    ggplot(df, aes(x = year, y = vol, fill = year)) +
      geom_col(alpha = 0.7, show.legend = FALSE) +
      labs(title = "Annual Volatility", x = NULL, y = "SD of Hourly Returns") +
      theme_minimal() +
      theme(axis.text.x = element_text(angle = 45, hjust = 1))
  })

  output$price_bands <- renderPlot({
    req(nrow(data()) > 0)
    df <- data() %>%
      mutate(
        ma_30d = zoo::rollapply(price, 720, mean, fill = NA, align = "right"),
        sd_30d = zoo::rollapply(price, 720, sd, fill = NA, align = "right"),
        upper = ma_30d + 2 * sd_30d,
        lower = ma_30d - 2 * sd_30d
      )
    ggplot(df, aes(x = date)) +
      geom_ribbon(aes(ymin = lower, ymax = upper), fill = "#f7931a", alpha = 0.15) +
      geom_line(aes(y = price), color = "#f7931a", size = 0.4, alpha = 0.6) +
      geom_line(aes(y = ma_30d), color = "#2c3e50", size = 0.8) +
      labs(title = "Price with 30-Day Bollinger Bands", x = NULL, y = "Price (USD)") +
      theme_minimal()
  })

  output$volume_chart <- renderPlot({
    req(nrow(data()) > 0)
    df <- data() %>%
      filter(!is.na(VolumeUSD)) %>%
      mutate(year = factor(year(date))) %>%
      group_by(year) %>%
      summarise(avg_vol = mean(VolumeUSD, na.rm = TRUE), .groups = "drop")
    ggplot(df, aes(x = year, y = avg_vol, fill = year)) +
      geom_col(alpha = 0.7, show.legend = FALSE) +
      scale_y_continuous(labels = scales::label_number(scale = 1e-9, suffix = "B")) +
      labs(title = "Average Daily Volume by Year", x = NULL, y = "Volume (USD)") +
      theme_minimal() +
      theme(axis.text.x = element_text(angle = 45, hjust = 1))
  })

  output$price_vs_volume <- renderPlot({
    req(nrow(data()) > 0)
    df <- data() %>%
      filter(!is.na(VolumeUSD), VolumeUSD > 0) %>%
      sample_n(min(5000, n()))
    ggplot(df, aes(x = price, y = VolumeUSD)) +
      geom_point(alpha = 0.3, color = "#3498db", size = 0.8) +
      scale_x_log10(labels = scales::dollar_format()) +
      scale_y_log10(labels = scales::label_number(scale = 1e-6, suffix = "M")) +
      geom_smooth(method = "lm", color = "#e74c3c", se = FALSE, size = 0.8) +
      labs(title = "Price vs Volume (sampled)", x = "Price (USD)", y = "Volume (USD)") +
      theme_minimal()
  })

  output$insights_content <- renderUI({
    req(nrow(data()) > 0)
    df <- data()
    r <- df$return[!is.na(df$return)]
    latest <- df %>% slice_max(date, n = 1) %>% slice(1)
    year_tbl <- df %>%
      arrange(year(date), date) %>%
      mutate(year = year(date)) %>%
      group_by(year) %>%
      summarise(
        avg_price = mean(price, na.rm = TRUE),
        min_price = min(price, na.rm = TRUE),
        max_price = max(price, na.rm = TRUE),
        annual_return = (last(price) / first(price) - 1) * 100,
        vol = sd(return, na.rm = TRUE) * sqrt(365 * 24),
        .groups = "drop"
      )
    best_year <- year_tbl %>% slice_max(annual_return, n = 1)
    worst_year <- year_tbl %>% slice_min(annual_return, n = 1)
    most_vol_year <- year_tbl %>% slice_max(vol, n = 1)

    tagList(
      h3("Key Insights from BTC Hourly Data"),
      br(),
      box(width = 12, solidHeader = TRUE, status = "warning",
        h4("Market Overview"),
        p(sprintf("The dataset spans from %s to %s, covering %s hourly records (%.1f years).",
          format(min(df$date), "%Y-%m-%d"), format(max(df$date), "%Y-%m-%d"),
          formatC(nrow(df), big.mark = ","),
          as.numeric(difftime(max(df$date), min(df$date), units = "days")) / 365.25))
      ),
      br(),
      box(width = 12, solidHeader = TRUE, status = "info",
        h4("Price Evolution"),
        p(sprintf("Bitcoin has grown from $%.0f to $%.0f — a remarkable journey.",
          min(df$price), latest$price)),
        p(sprintf("All-time high in this dataset: $%.0f.", max(df$price))),
        p("The log-scale distribution shows the characteristic right-skew of an asset that has appreciated dramatically over time.")
      ),
      br(),
      box(width = 12, solidHeader = TRUE, status = "success",
        h4("Return Patterns"),
        p(sprintf("Hourly returns average %.4f%% with a standard deviation of %.4f%%.",
          mean(r) * 100, sd(r) * 100)),
        p(sprintf("Positive hourly returns occur %.1f%% of the time; negative %.1f%%.",
          mean(r > 0) * 100, mean(r < 0) * 100)),
        p("The return distribution is approximately symmetric on an hourly basis, though with heavy tails (kurtosis). Extreme moves (>5% in one hour) are rare but do occur.")
      ),
      br(),
      box(width = 12, solidHeader = TRUE, status = "danger",
        h4("Volatility Insights"),
        p(sprintf("Most volatile year: %s (annualized volatility %.1f%%).",
          most_vol_year$year[1], most_vol_year$vol[1])),
        p("Volatility is not constant — it clusters in time. Periods of high volatility (2013, 2017-2018, 2020-2022) correspond to major bull runs and corrections."),
        p("The 7-day rolling volatility provides early signals of market regime changes.")
      ),
      br(),
      box(width = 12, solidHeader = TRUE, status = "primary",
        h4("Annual Performance"),
        p(sprintf("Best year: %s (%.1f%%).", best_year$year[1], best_year$annual_return[1])),
        p(sprintf("Worst year: %s (%.1f%%).", worst_year$year[1], worst_year$annual_return[1])),
        p("Bitcoin has had more positive years than negative ones, though the drawdowns can be severe (>50% from peak)."),
        br(),
        tableOutput("year_perf_table")
      ),
      br(),
      box(width = 12, solidHeader = TRUE, status = "warning",
        h4("Calendar Patterns"),
        p("Price shows modest variation by day of week and hour of day, but these patterns are not strong enough to be reliably tradable after accounting for transaction costs."),
        p("The intraday pattern (by hour UTC) shows slightly lower prices during Asian trading hours and higher during US/European overlap.")
      ),
      br(),
      box(width = 12, solidHeader = TRUE, status = "info",
        h4("Volume Dynamics"),
        p("Trading volume has generally increased over time, with peaks during price discovery events."),
        p("Volume and price show a weak positive correlation — higher prices tend to attract more trading activity, though the relationship is noisy.")
      )
    )
  })

  output$year_perf_table <- renderTable({
    req(nrow(data()) > 0)
    data() %>%
      arrange(date) %>%
      mutate(year = year(date)) %>%
      group_by(year) %>%
      summarise(
        price_first = first(price),
        price_last = last(price),
        .groups = "drop"
      ) %>%
      mutate(
        return = (price_last / price_first - 1) * 100,
        price_first = sprintf("$%.0f", price_first),
        price_last = sprintf("$%.0f", price_last),
        return = sprintf("%+.1f%%", return)
      ) %>%
      rename(Year = year, `Open` = price_first, `Close` = price_last, `Return` = return)
  }, striped = TRUE, bordered = TRUE, hover = TRUE)

  output$download_csv <- downloadHandler(
    filename = function() {
      paste0("btc_hourly_", Sys.Date(), ".csv")
    },
    content = function(file) {
      write.csv(data(), file, row.names = FALSE)
    }
  )

  observeEvent(input$report, {
    showModal(modalDialog(
      title = "Generating report...",
      "Please wait while the report is being generated.",
      footer = NULL, easyClose = FALSE, size = "s"
    ))

    html_file <- rmarkdown::render("report.Rmd",
      params = list(data = data()),
      quiet = TRUE,
      output_format = "html_document",
      output_dir = tempdir()
    )

    report_name <- paste0("btc_aed_report_", format(Sys.time(), "%Y%m%d_%H%M%S"), ".html")
    dir.create("www", showWarnings = FALSE)
    file.copy(html_file, file.path("www", report_name), overwrite = TRUE)

    showModal(modalDialog(
      title = "BTC AED Report",
      size = "l",
      tags$iframe(src = report_name, style = "width: 100%; height: 80vh; border: none;"),
      easyClose = TRUE,
      footer = tagList(
        tags$a(href = report_name, target = "_blank", class = "btn btn-primary",
               icon = icon("external-link-alt"), "Open in new tab"),
        downloadButton("download_report", "Download HTML"),
        modalButton("Close")
      )
    ))
  })

  output$download_report <- downloadHandler(
    filename = function() {
      paste0("btc_aed_report_", Sys.Date(), ".html")
    },
    content = function(file) {
      src_dir <- "www"
      report_files <- list.files(src_dir, pattern = "^btc_aed_report_.*\\.html$", full.names = TRUE)
      if (length(report_files) > 0) {
        file.copy(sort(report_files, decreasing = TRUE)[1], file)
      }
    }
  )
}

shinyApp(ui, server)
