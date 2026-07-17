# Economic Indicator Forecaster

An interactive R Shiny app that uses ARIMA and ETS time-series models to forecast four key US economic indicators — GDP growth, CPI inflation, unemployment, and the Federal Funds Rate — with confidence intervals, model comparison, recession signals, and cross-indicator correlation analysis.

## Features

- **4 economic indicators** — GDP growth, CPI inflation, unemployment, Federal Funds Rate (1995–2024)
- **ARIMA auto-selection** — Hyndman-Khandakar algorithm selects optimal (p,d,q) by AIC
- **ETS overlay** — compare ARIMA vs. Exponential Smoothing side-by-side
- **80% and 95% confidence intervals** on all forecasts
- **Hold-out backtest** — trains on data through 2021, tests on 2022–2024
- **Accuracy metrics** — MAE, RMSE, MAPE for all 4 models
- **STL decomposition** — trend, seasonality, and remainder components
- **Recession early warning** — yield curve spread, recession probability (probit model), leading indicator index
- **Cross-indicator correlation heatmap** — GDP, CPI, unemployment, Fed rate, yield spread
- **NBER recession shading** — 2001, 2008–09, and 2020 recessions shown on all charts

## Models compared

| Model | Description |
|-------|-------------|
| Auto ARIMA | Hyndman-Khandakar algorithm, AIC-optimized |
| ETS | Error-Trend-Seasonality state space model |
| Holt-Winters | Triple exponential smoothing |
| Naive | Seasonal naïve benchmark |

## Files

| File | Description |
|------|-------------|
| `app.R` | Shiny UI + server |
| `data.R` | Historical FRED data (1995 Q1 – 2024 Q2) |
| `models.R` | Forecast fitting, accuracy comparison, all plot functions |

## How to run

```r
install.packages(c("shiny","shinydashboard","ggplot2","dplyr",
                   "tidyr","scales","forecast","zoo","patchwork"))

shiny::runApp("economic-indicator-forecaster")
```

## Connect to live FRED data

```r
install.packages("fredr")
fredr::fredr_set_key("YOUR_FRED_API_KEY")  # free at fred.stlouisfed.org

# GDP
gdp_live <- fredr::fredr(series_id="A191RL1Q225SBEA", frequency="q")

# CPI (YoY)
cpi_live <- fredr::fredr(series_id="CPIAUCSL", frequency="q",
                          units="pc1")  # percent change from year ago

# Unemployment
unemp_live <- fredr::fredr(series_id="UNRATE", frequency="q")

# Fed Funds Rate
fed_live <- fredr::fredr(series_id="FEDFUNDS", frequency="q")
```

## ARIMA methodology

Auto ARIMA selects optimal (p,d,q)(P,D,Q)[4] by:
1. Testing stationarity with KPSS and ADF tests
2. Determining differencing order d
3. Searching over AR and MA terms to minimize AIC
4. Testing seasonal components at frequency=4 (quarterly)

## Deploy to shinyapps.io

```r
install.packages("rsconnect")
rsconnect::deployApp("economic-indicator-forecaster")
```

## Resume description

> **Economic Indicator Forecaster** | R Shiny | [GitHub] | [Live Demo]
> Time-series forecasting dashboard for US macroeconomic indicators (GDP, CPI, unemployment, Fed Funds Rate) using Auto ARIMA and ETS models. Features AIC-optimized model selection, 80%/95% confidence intervals, hold-out backtesting with MAE/RMSE/MAPE metrics, STL decomposition, yield curve recession signals, and cross-indicator correlation heatmaps. Built with R, Shiny, forecast, and ggplot2.
