library(shiny)
library(ggplot2)

required_columns <- c(
  "timestamp",
  "machine_id",
  "component",
  "vibration_mm_s",
  "temperature_c",
  "failure_event"
)

load_sensor_data <- function(path) {
  data <- read.csv(path, stringsAsFactors = FALSE)
  missing_columns <- setdiff(required_columns, names(data))

  if (length(missing_columns) > 0) {
    stop(paste("Missing required columns:", paste(missing_columns, collapse = ", ")))
  }

  data$timestamp <- as.POSIXct(data$timestamp, tz = "UTC")
  data$failure_event <- as.integer(data$failure_event)
  data
}

calculate_mtbf_hours <- function(data) {
  failure_times <- sort(data$timestamp[data$failure_event == 1])

  if (length(failure_times) < 2) {
    return(NA_real_)
  }

  intervals <- diff(as.numeric(failure_times)) / 3600
  mean(intervals)
}

detect_rca_findings <- function(data, vibration_limit, temperature_limit) {
  high_vibration <- mean(data$vibration_mm_s > vibration_limit) * 100
  high_temperature <- mean(data$temperature_c > temperature_limit) * 100
  last_failure <- tail(data[data$failure_event == 1, ], 1)

  findings <- c()

  if (high_vibration >= 20) {
    findings <- c(
      findings,
      "Likely imbalance, misalignment, bearing looseness, or impeller wear due to repeated high vibration."
    )
  }

  if (high_temperature >= 20) {
    findings <- c(
      findings,
      "Likely lubrication degradation, bearing friction, cooling restriction, or seal-related thermal stress."
    )
  }

  if (nrow(last_failure) == 1 && last_failure$vibration_mm_s > vibration_limit && last_failure$temperature_c > temperature_limit) {
    findings <- c(
      findings,
      "Failure event occurred during combined vibration and heat stress, suggesting accelerated physical wear-out."
    )
  }

  if (length(findings) == 0) {
    findings <- "No major RCA trigger detected using the current vibration and temperature thresholds."
  }

  findings
}

estimate_weibull <- function(data) {
  failure_times <- sort(data$timestamp[data$failure_event == 1])

  if (length(failure_times) < 2) {
    return(NULL)
  }

  intervals <- as.numeric(diff(failure_times)) / 3600
  intervals <- intervals[intervals > 0]

  if (length(intervals) < 2) {
    return(NULL)
  }

  intervals <- sort(intervals)
  rank <- seq_along(intervals)
  median_rank <- (rank - 0.3) / (length(intervals) + 0.4)
  weibull_fit <- lm(log(-log(1 - median_rank)) ~ log(intervals))

  shape <- as.numeric(coef(weibull_fit)[2])
  scale <- exp(-as.numeric(coef(weibull_fit)[1]) / shape)

  time_grid <- seq(0, max(intervals) * 1.5, length.out = 100)
  reliability <- exp(-((time_grid / scale) ^ shape))

  data.frame(
    hours = time_grid,
    reliability = reliability,
    failure_probability = 1 - reliability
  )
}

sample_path <- file.path("data", "sample_sensor_log.csv")

ui <- fluidPage(
  tags$head(
    tags$style(HTML("
      body { background: #f6f7f9; color: #1f2933; }
      .title-panel { margin-bottom: 18px; }
      .metric-card {
        background: #ffffff;
        border: 1px solid #d9dee7;
        border-radius: 8px;
        padding: 16px;
        min-height: 112px;
      }
      .metric-value { font-size: 28px; font-weight: 700; color: #174ea6; }
      .metric-label { color: #52606d; font-size: 14px; }
      .section-card {
        background: #ffffff;
        border: 1px solid #d9dee7;
        border-radius: 8px;
        padding: 18px;
        margin-bottom: 18px;
      }
      .rca-item {
        border-left: 4px solid #d97706;
        padding: 8px 12px;
        margin-bottom: 10px;
        background: #fff7ed;
      }
    "))
  ),
  div(
    class = "title-panel",
    h2("Rotating Machinery RCA & Predictive Reliability Dashboard"),
    p("Analyze vibration and thermal logs, calculate MTBF, and estimate Weibull wear-out behavior.")
  ),
  sidebarLayout(
    sidebarPanel(
      fileInput("sensor_file", "Upload Sensor Log CSV", accept = ".csv"),
      tags$hr(),
      sliderInput("vibration_limit", "Vibration Alert Limit (mm/s)", min = 2, max = 20, value = 7, step = 0.5),
      sliderInput("temperature_limit", "Temperature Alert Limit (C)", min = 40, max = 120, value = 85, step = 1),
      checkboxInput("use_sample", "Use included sample data", value = TRUE),
      tags$hr(),
      p("Required columns: timestamp, machine_id, component, vibration_mm_s, temperature_c, failure_event")
    ),
    mainPanel(
      fluidRow(
        column(4, div(class = "metric-card", div(class = "metric-label", "MTBF"), div(class = "metric-value", textOutput("mtbf")))),
        column(4, div(class = "metric-card", div(class = "metric-label", "Failure Events"), div(class = "metric-value", textOutput("failures")))),
        column(4, div(class = "metric-card", div(class = "metric-label", "High-Risk Readings"), div(class = "metric-value", textOutput("risk_readings"))))
      ),
      br(),
      div(class = "section-card", h4("Sensor Trend"), plotOutput("sensor_plot", height = "300px")),
      div(class = "section-card", h4("Weibull Reliability Curve"), plotOutput("weibull_plot", height = "300px")),
      div(class = "section-card", h4("Automated RCA Findings"), uiOutput("rca_findings")),
      div(class = "section-card", h4("Sensor Log Preview"), tableOutput("preview"))
    )
  )
)

server <- function(input, output) {
  sensor_data <- reactive({
    if (!is.null(input$sensor_file) && !input$use_sample) {
      return(load_sensor_data(input$sensor_file$datapath))
    }

    load_sensor_data(sample_path)
  })

  output$mtbf <- renderText({
    mtbf <- calculate_mtbf_hours(sensor_data())
    if (is.na(mtbf)) {
      return("N/A")
    }
    paste0(round(mtbf, 1), " hrs")
  })

  output$failures <- renderText({
    sum(sensor_data()$failure_event == 1)
  })

  output$risk_readings <- renderText({
    data <- sensor_data()
    risk_count <- sum(
      data$vibration_mm_s > input$vibration_limit |
        data$temperature_c > input$temperature_limit
    )
    paste0(risk_count, " / ", nrow(data))
  })

  output$sensor_plot <- renderPlot({
    data <- sensor_data()

    ggplot(data, aes(x = timestamp)) +
      geom_line(aes(y = vibration_mm_s, color = "Vibration mm/s"), linewidth = 1) +
      geom_line(aes(y = temperature_c / 10, color = "Temperature C / 10"), linewidth = 1) +
      geom_point(
        data = data[data$failure_event == 1, ],
        aes(y = vibration_mm_s),
        color = "#b91c1c",
        size = 3
      ) +
      geom_hline(yintercept = input$vibration_limit, linetype = "dashed", color = "#b91c1c") +
      labs(x = "Timestamp", y = "Sensor Reading", color = "Metric") +
      theme_minimal()
  })

  output$weibull_plot <- renderPlot({
    weibull_data <- estimate_weibull(sensor_data())

    if (is.null(weibull_data)) {
      plot.new()
      text(0.5, 0.5, "Need at least two failure events to estimate Weibull behavior.")
      return()
    }

    ggplot(weibull_data, aes(x = hours, y = reliability)) +
      geom_line(color = "#174ea6", linewidth = 1.2) +
      geom_area(fill = "#dbeafe", alpha = 0.6) +
      scale_y_continuous(labels = scales::percent_format()) +
      labs(x = "Operating Hours", y = "Estimated Reliability") +
      theme_minimal()
  })

  output$rca_findings <- renderUI({
    findings <- detect_rca_findings(
      sensor_data(),
      input$vibration_limit,
      input$temperature_limit
    )

    tagList(lapply(findings, function(item) div(class = "rca-item", item)))
  })

  output$preview <- renderTable({
    head(sensor_data(), 10)
  })
}

shinyApp(ui, server)
