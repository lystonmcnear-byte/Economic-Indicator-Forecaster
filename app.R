# ============================================================
# ECONOMIC INDICATOR FORECASTER — R Shiny App
# ============================================================
# Uses ARIMA and ETS time-series models to forecast:
# - GDP Growth Rate
# - Inflation (CPI)
# - Unemployment Rate
# - Federal Funds Rate
# Sources historical data from FRED (simulated here).
# Plots confidence intervals, compares model accuracy
# with MAE, RMSE, and MAPE metrics.
# ============================================================

library(shiny)
library(ggplot2)
library(dplyr)
library(tidyr)
library(scales)
library(shinydashboard)
library(forecast)
library(zoo)

source("data.R")
source("models.R")

# ============================================================
# UI
# ============================================================
ui <- dashboardPage(
  skin = "purple",

  dashboardHeader(title = "Economic Indicator Forecaster", titleWidth = 320),

  dashboardSidebar(
    width = 290,
    sidebarMenu(
      menuItem("Forecast",        tabName = "forecast",  icon = icon("chart-line")),
      menuItem("Model Comparison",tabName = "compare",   icon = icon("balance-scale")),
      menuItem("Recession Signals",tabName="recession",  icon = icon("exclamation-triangle")),
      menuItem("Correlation",     tabName = "corr",      icon = icon("th")),
      menuItem("Methodology",     tabName = "method",    icon = icon("book"))
    ),

    hr(),
    h5("INDICATOR", style="padding-left:15px;color:#aaa;font-size:11px;letter-spacing:1px;"),
    selectInput("indicator", label=NULL,
      choices = list(
        "GDP Growth Rate (%)"        = "gdp",
        "Inflation — CPI YoY (%)"   = "cpi",
        "Unemployment Rate (%)"      = "unemployment",
        "Federal Funds Rate (%)"     = "fed_rate"
      ),
      selected = "gdp"
    ),

    hr(),
    h5("FORECAST SETTINGS", style="padding-left:15px;color:#aaa;font-size:11px;letter-spacing:1px;"),
    sliderInput("horizon", "Forecast horizon (quarters)", min=2, max=16, value=8, step=2),
    selectInput("model_type", "Primary model",
      choices = c("Auto ARIMA"="auto_arima",
                  "ETS (Exponential Smoothing)"="ets",
                  "Holt-Winters"="hw",
                  "Naive (Benchmark)"="naive"),
      selected = "auto_arima"
    ),
    checkboxInput("show_ets",    "Overlay ETS",        value=TRUE),
    checkboxInput("show_ci",     "Show confidence intervals", value=TRUE),
    checkboxInput("show_actual", "Show actuals",        value=TRUE),

    hr(),
    h5("HISTORY", style="padding-left:15px;color:#aaa;font-size:11px;letter-spacing:1px;"),
    sliderInput("history_years", "Years of history shown", min=5, max=30, value=15, step=5),

    hr(),
    actionButton("run_forecast", "Run Forecast", class="btn-primary btn-block", icon=icon("play"))
  ),

  dashboardBody(
    tags$head(tags$style(HTML("
      .content-wrapper { background-color: #f4f6f9; }
      .box { border-top: 3px solid #605ca8; }
      .metric-box { background:white; border-radius:8px; padding:14px 18px;
                    box-shadow:0 1px 4px rgba(0,0,0,0.1); text-align:center; margin-bottom:12px; }
      .metric-label { font-size:11px; color:#888; text-transform:uppercase;
                      letter-spacing:0.05em; margin-bottom:4px; }
      .metric-value { font-size:24px; font-weight:600; font-family:monospace; }
      .metric-sub   { font-size:11px; color:#aaa; margin-top:2px; }
      .purple { color: #605ca8; } .green { color: #27ae60; }
      .red    { color: #e74c3c; } .orange { color: #e67e22; }
      .signal-box { border-radius:8px; padding:12px 14px; margin-bottom:8px; font-size:13px; }
      .signal-green  { background:#eafaf1; border-left:4px solid #27ae60; }
      .signal-yellow { background:#fef9e7; border-left:4px solid #f39c12; }
      .signal-red    { background:#fdedec; border-left:4px solid #e74c3c; }
    "))),

    tabItems(

      # ── TAB 1: Forecast ───────────────────────────────────
      tabItem(tabName="forecast",

        fluidRow(column(12,
          h3(textOutput("forecast_title"), style="margin-bottom:4px;"),
          p("Historical data sourced from FRED. Forecasts use ARIMA and ETS time-series models.",
            style="color:#888; margin-bottom:18px;")
        )),

        # KPI metrics
        fluidRow(
          column(2, div(class="metric-box",
            div(class="metric-label", "Latest Value"),
            div(class="metric-value purple", textOutput("latest_value")),
            div(class="metric-sub", textOutput("latest_date")))),
          column(2, div(class="metric-box",
            div(class="metric-label", "1yr Change"),
            div(class="metric-value", textOutput("yr_change")),
            div(class="metric-sub", "Year-over-year"))),
          column(2, div(class="metric-box",
            div(class="metric-label", "Forecast (4Q)"),
            div(class="metric-value purple", textOutput("forecast_4q")),
            div(class="metric-sub", "4 quarters ahead"))),
          column(2, div(class="metric-box",
            div(class="metric-label", "Forecast (8Q)"),
            div(class="metric-value", textOutput("forecast_8q")),
            div(class="metric-sub", "8 quarters ahead"))),
          column(2, div(class="metric-box",
            div(class="metric-label", "Trend"),
            div(class="metric-value", textOutput("trend_direction")),
            div(class="metric-sub", "Recent momentum"))),
          column(2, div(class="metric-box",
            div(class="metric-label", "ARIMA Order"),
            div(class="metric-value", textOutput("arima_order")),
            div(class="metric-sub", "Selected by AIC")))
        ),

        fluidRow(
          box(title="Forecast with Confidence Intervals", width=9,
              solidHeader=TRUE, status="primary",
              plotOutput("forecast_plot", height="380px")),
          box(title="Model Summary", width=3,
              solidHeader=TRUE, status="primary",
              verbatimTextOutput("model_summary_text"))
        ),

        fluidRow(
          box(title="Forecast Table", width=5,
              solidHeader=TRUE, status="info",
              tableOutput("forecast_table")),
          box(title="Decomposition — Trend / Seasonal / Remainder", width=7,
              solidHeader=TRUE, status="info",
              plotOutput("decomp_plot", height="260px"))
        )
      ),

      # ── TAB 2: Model Comparison ───────────────────────────
      tabItem(tabName="compare",
        fluidRow(column(12, h3("Model Accuracy Comparison"),
          p("Hold-out backtest: models trained on data up to 2021, tested on 2022–2024.",
            style="color:#888; margin-bottom:18px;"))),

        fluidRow(
          box(title="Accuracy Metrics — All Models", width=7,
              solidHeader=TRUE, status="success",
              tableOutput("accuracy_table")),
          box(title="RMSE Comparison", width=5,
              solidHeader=TRUE, status="success",
              plotOutput("rmse_plot", height="240px"))
        ),

        fluidRow(
          box(title="Fitted vs. Actual (in-sample)", width=12,
              solidHeader=TRUE, status="warning",
              plotOutput("fitted_plot", height="280px"))
        )
      ),

      # ── TAB 3: Recession Signals ──────────────────────────
      tabItem(tabName="recession",
        fluidRow(column(12, h3("Recession Early Warning Signals"),
          p("Multi-indicator dashboard tracking key leading economic indicators.",
            style="color:#888; margin-bottom:18px;"))),

        fluidRow(
          column(4,
            h4("Current Signal Dashboard"),
            uiOutput("recession_signals")
          ),
          column(8,
            box(title="Yield Curve Spread (10yr − 2yr Treasury)", width=12,
                solidHeader=TRUE, status="danger",
                plotOutput("yield_curve_plot", height="260px"))
          )
        ),

        fluidRow(
          box(title="Leading Indicator Index", width=6,
              solidHeader=TRUE, status="warning",
              plotOutput("leading_index_plot", height="260px")),
          box(title="Recession Probability (Probit Model)", width=6,
              solidHeader=TRUE, status="danger",
              plotOutput("recession_prob_plot", height="260px"))
        )
      ),

      # ── TAB 4: Correlation ────────────────────────────────
      tabItem(tabName="corr",
        fluidRow(column(12, h3("Cross-Indicator Correlation"),
          p("How do economic indicators move together over time?",
            style="color:#888; margin-bottom:18px;"))),

        fluidRow(
          box(title="Indicator Correlation Heatmap", width=7,
              solidHeader=TRUE, status="info",
              plotOutput("indicator_corr_heatmap", height="380px")),
          box(title="Pairwise Scatter: GDP vs. Indicators", width=5,
              solidHeader=TRUE, status="info",
              plotOutput("gdp_scatter", height="380px"))
        )
      ),

      # ── TAB 5: Methodology ───────────────────────────────
      tabItem(tabName="method",
        fluidRow(column(12, h3("Methodology"))),
        fluidRow(
          box(title="Time-Series Models", width=6, solidHeader=TRUE, status="primary",
            h4("ARIMA (AutoRegressive Integrated Moving Average)"),
            p("ARIMA(p,d,q) models capture autocorrelation in time series."),
            tags$ul(
              tags$li(strong("p:"), " AR order — how many lagged values predict current value"),
              tags$li(strong("d:"), " Differencing order — makes series stationary"),
              tags$li(strong("q:"), " MA order — how many lagged forecast errors are used")
            ),
            p("Auto ARIMA uses the Hyndman-Khandakar algorithm to select the
               optimal (p,d,q) by minimizing AIC (Akaike Information Criterion)."),
            hr(),
            h4("ETS (Error, Trend, Seasonality)"),
            p("State space model with exponential smoothing. Three components:"),
            tags$ul(
              tags$li(strong("Error:"), " Additive (A) or Multiplicative (M)"),
              tags$li(strong("Trend:"), " None (N), Additive (A), or Damped (Ad)"),
              tags$li(strong("Seasonal:"), " None (N), Additive (A), or Multiplicative (M)")
            )
          ),
          box(title="Accuracy Metrics", width=6, solidHeader=TRUE, status="info",
            tags$table(class="table table-bordered table-sm",
              tags$thead(tags$tr(
                tags$th("Metric"), tags$th("Formula"), tags$th("Interpretation")
              )),
              tags$tbody(
                tags$tr(tags$td("MAE"),  tags$td("mean(|actual − forecast|)"),  tags$td("Average absolute error")),
                tags$tr(tags$td("RMSE"), tags$td("sqrt(mean((actual−forecast)²))"), tags$td("Penalizes large errors")),
                tags$tr(tags$td("MAPE"), tags$td("mean(|error/actual|) × 100"), tags$td("% error — scale independent")),
                tags$tr(tags$td("AIC"),  tags$td("2k − 2ln(L)"),                tags$td("Model selection criterion"))
              )
            ),
            hr(),
            h4("Data Sources"),
            tags$ul(
              tags$li(strong("GDP:"), " Bureau of Economic Analysis (BEA)"),
              tags$li(strong("CPI:"), " Bureau of Labor Statistics (BLS)"),
              tags$li(strong("Unemployment:"), " BLS Current Population Survey"),
              tags$li(strong("Fed Rate:"), " Federal Reserve (FRED: FEDFUNDS)")
            ),
            p("In production: connect via", code("fredr"), "package using FRED API key.")
          )
        )
      )
    )
  )
)

# ============================================================
# SERVER
# ============================================================
server <- function(input, output, session) {

  # ── Selected indicator data ───────────────────────────────
  indicator_data <- reactive({
    ECONOMIC_DATA[[input$indicator]]
  })

  # ── Run forecast on button click ──────────────────────────
  forecast_result <- eventReactive(input$run_forecast, {
    withProgress(message="Fitting time-series models...", value=0, {
      incProgress(0.3, detail="Fitting ARIMA model")
      data <- indicator_data()
      ts_data <- ts(data$value, start=c(data$year[1], data$quarter[1]), frequency=4)

      result <- fit_forecast(ts_data, input$model_type, input$horizon)
      incProgress(0.7, detail="Computing confidence intervals")
      result
    })
  }, ignoreNULL=FALSE)

  # ── Title ─────────────────────────────────────────────────
  output$forecast_title <- renderText({
    INDICATOR_LABELS[[input$indicator]]
  })

  # ── KPI metrics ───────────────────────────────────────────
  output$latest_value <- renderText({
    d <- indicator_data()
    paste0(round(tail(d$value, 1), 2), "%")
  })
  output$latest_date <- renderText({
    d <- indicator_data()
    paste0("Q", tail(d$quarter,1), " ", tail(d$year,1))
  })
  output$yr_change <- renderText({
    d <- indicator_data()
    n <- nrow(d)
    if (n < 5) return("N/A")
    chg <- tail(d$value,1) - d$value[n-4]
    paste0(ifelse(chg>=0,"+",""), round(chg,2), " pp")
  })
  output$forecast_4q <- renderText({
    res <- forecast_result(); req(res)
    h   <- min(4, input$horizon)
    paste0(round(res$mean[h], 2), "%")
  })
  output$forecast_8q <- renderText({
    res <- forecast_result(); req(res)
    h   <- min(8, input$horizon)
    paste0(round(res$mean[h], 2), "%")
  })
  output$trend_direction <- renderText({
    d <- indicator_data()
    n <- nrow(d)
    if (n < 3) return("N/A")
    recent <- tail(d$value, 4)
    lm_fit <- lm(recent ~ seq_along(recent))
    slope  <- coef(lm_fit)[2]
    if (slope > 0.1)       "↑ Rising"
    else if (slope < -0.1) "↓ Falling"
    else                   "→ Stable"
  })
  output$arima_order <- renderText({
    res <- forecast_result(); req(res)
    if (!is.null(res$arima_order)) res$arima_order else "ETS"
  })

  # ── Main forecast plot ────────────────────────────────────
  output$forecast_plot <- renderPlot({
    res  <- forecast_result(); req(res)
    data <- indicator_data()
    plot_forecast(res, data, input$indicator, input$history_years,
                  input$show_ci, input$show_ets, input$show_actual, input$horizon)
  })

  # ── Model summary ─────────────────────────────────────────
  output$model_summary_text <- renderPrint({
    res <- forecast_result(); req(res)
    if (!is.null(res$model_obj)) {
      cat("Model:", res$model_name, "\n\n")
      if (!is.null(res$arima_order)) cat("Order:", res$arima_order, "\n")
      cat("AIC:", round(res$aic, 2), "\n")
      cat("AICc:", round(res$aicc, 2), "\n")
      cat("BIC:", round(res$bic, 2), "\n")
      cat("\nIn-sample accuracy:\n")
      cat("  MAE: ", round(res$mae, 4), "\n")
      cat("  RMSE:", round(res$rmse, 4), "\n")
      cat("  MAPE:", round(res$mape, 2), "%\n")
    }
  })

  # ── Forecast table ────────────────────────────────────────
  output$forecast_table <- renderTable({
    res  <- forecast_result(); req(res)
    data <- indicator_data()
    last_year <- tail(data$year, 1)
    last_q    <- tail(data$quarter, 1)

    quarters <- sapply(seq_len(input$horizon), function(i) {
      q_abs <- last_q + i
      yr    <- last_year + (q_abs - 1) %/% 4
      q     <- ((q_abs - 1) %% 4) + 1
      paste0("Q", q, " ", yr)
    })

    df <- data.frame(
      Quarter   = quarters,
      Forecast  = paste0(round(res$mean, 2), "%"),
      `Lower 80%` = paste0(round(res$lower80, 2), "%"),
      `Upper 80%` = paste0(round(res$upper80, 2), "%"),
      `Lower 95%` = paste0(round(res$lower95, 2), "%"),
      `Upper 95%` = paste0(round(res$upper95, 2), "%"),
      check.names = FALSE
    )
    df
  }, striped=TRUE, bordered=TRUE, hover=TRUE)

  # ── Decomposition plot ────────────────────────────────────
  output$decomp_plot <- renderPlot({
    data    <- indicator_data()
    ts_data <- ts(data$value, start=c(data$year[1], data$quarter[1]), frequency=4)
    plot_decomposition(ts_data, input$indicator)
  })

  # ── Accuracy comparison table ─────────────────────────────
  output$accuracy_table <- renderTable({
    data    <- indicator_data()
    ts_data <- ts(data$value, start=c(data$year[1], data$quarter[1]), frequency=4)
    compare_models(ts_data)
  }, striped=TRUE, bordered=TRUE, hover=TRUE)

  # ── RMSE bar chart ────────────────────────────────────────
  output$rmse_plot <- renderPlot({
    data    <- indicator_data()
    ts_data <- ts(data$value, start=c(data$year[1], data$quarter[1]), frequency=4)
    acc_df  <- compare_models(ts_data)
    ggplot(acc_df, aes(x=reorder(Model, RMSE), y=RMSE, fill=Model)) +
      geom_col(show.legend=FALSE) +
      coord_flip() +
      scale_fill_brewer(palette="Set2") +
      labs(x=NULL, y="RMSE (lower = better)") +
      theme_minimal(base_size=12) +
      theme(panel.grid.minor=element_blank())
  })

  # ── Fitted vs actual ─────────────────────────────────────
  output$fitted_plot <- renderPlot({
    res  <- forecast_result(); req(res)
    data <- indicator_data()
    plot_fitted(res, data, input$indicator)
  })

  # ── Recession signals ─────────────────────────────────────
  output$recession_signals <- renderUI({
    signals <- compute_recession_signals()
    tagList(lapply(signals, function(s) {
      cls <- paste0("signal-box signal-", s$color)
      div(class=cls, strong(s$name), br(), s$value, br(),
          span(s$interpretation, style="color:#666; font-size:12px;"))
    }))
  })

  output$yield_curve_plot <- renderPlot({
    plot_yield_curve()
  })

  output$leading_index_plot <- renderPlot({
    plot_leading_index()
  })

  output$recession_prob_plot <- renderPlot({
    plot_recession_probability()
  })

  # ── Cross-indicator correlation ───────────────────────────
  output$indicator_corr_heatmap <- renderPlot({
    plot_indicator_correlation()
  })

  output$gdp_scatter <- renderPlot({
    plot_gdp_scatter(input$indicator)
  })
}

shinyApp(ui=ui, server=server)
