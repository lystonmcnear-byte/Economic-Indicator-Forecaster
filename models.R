# ============================================================
# MODELS.R — Forecasting & Visualization Functions
# ============================================================

library(forecast)
library(ggplot2)
library(dplyr)
library(scales)

# ── fit_forecast() ────────────────────────────────────────────
fit_forecast <- function(ts_data, model_type="auto_arima", horizon=8) {

  # Fit primary model
  if (model_type == "auto_arima") {
    fit <- auto.arima(ts_data, stepwise=FALSE, approximation=FALSE,
                      ic="aic", seasonal=TRUE)
    order_str <- paste0("ARIMA(",
      paste(arimaorder(fit), collapse=","), ")")
  } else if (model_type == "ets") {
    fit <- ets(ts_data)
    order_str <- NULL
  } else if (model_type == "hw") {
    fit <- tryCatch(HoltWinters(ts_data), error=function(e) ets(ts_data))
    order_str <- NULL
  } else {
    fit <- naive(ts_data, h=horizon)
    fcast <- fit
    acc   <- accuracy(fcast)
    return(list(
      model_obj  = fit,
      model_name = "Naive",
      mean       = as.numeric(fcast$mean),
      lower80    = as.numeric(fcast$lower[,1]),
      upper80    = as.numeric(fcast$upper[,1]),
      lower95    = as.numeric(fcast$lower[,2]),
      upper95    = as.numeric(fcast$upper[,2]),
      fitted     = as.numeric(fitted(fcast)),
      arima_order= NULL,
      aic=NA, aicc=NA, bic=NA,
      mae=acc[1,"MAE"], rmse=acc[1,"RMSE"], mape=acc[1,"MAPE"]
    ))
  }

  fcast <- forecast(fit, h=horizon, level=c(80,95))
  acc   <- accuracy(fit)

  list(
    model_obj   = fit,
    model_name  = if (model_type=="auto_arima") order_str else toupper(model_type),
    mean        = as.numeric(fcast$mean),
    lower80     = as.numeric(fcast$lower[,1]),
    upper80     = as.numeric(fcast$upper[,1]),
    lower95     = as.numeric(fcast$lower[,2]),
    upper95     = as.numeric(fcast$upper[,2]),
    fitted      = as.numeric(fitted(fit)),
    arima_order = order_str,
    aic         = tryCatch(AIC(fit), error=function(e) NA),
    aicc        = tryCatch(fit$aicc,  error=function(e) NA),
    bic         = tryCatch(BIC(fit),  error=function(e) NA),
    mae         = acc[1,"MAE"],
    rmse        = acc[1,"RMSE"],
    mape        = acc[1,"MAPE"]
  )
}

# ── compare_models() ─────────────────────────────────────────
# Hold-out backtest: train up to 2021, test on 2022+
compare_models <- function(ts_data) {
  train_end <- min(length(ts_data) - 8, length(ts_data))
  if (train_end < 20) train_end <- round(length(ts_data) * 0.8)

  train <- head(ts_data, train_end)
  test  <- tail(ts_data, length(ts_data) - train_end)
  h     <- length(test)

  models <- list(
    "Auto ARIMA"  = tryCatch(forecast(auto.arima(train, stepwise=TRUE), h=h), error=function(e) naive(train,h)),
    "ETS"         = tryCatch(forecast(ets(train), h=h), error=function(e) naive(train,h)),
    "Holt-Winters"= tryCatch(forecast(HoltWinters(train), h=h), error=function(e) naive(train,h)),
    "Naive"       = naive(train, h=h)
  )

  rows <- lapply(names(models), function(nm) {
    fc  <- as.numeric(models[[nm]]$mean)
    act <- as.numeric(test)
    n   <- min(length(fc), length(act))
    err <- act[1:n] - fc[1:n]
    data.frame(
      Model = nm,
      MAE   = round(mean(abs(err)), 4),
      RMSE  = round(sqrt(mean(err^2)), 4),
      MAPE  = round(mean(abs(err/act[1:n]))*100, 2),
      check.names=FALSE
    )
  })

  do.call(rbind, rows)
}

# ── plot_forecast() ───────────────────────────────────────────
plot_forecast <- function(res, data, indicator, history_years,
                           show_ci, show_ets, show_actual, horizon) {
  # Trim history
  cutoff <- max(data$date) - history_years*365
  hist   <- data[data$date >= cutoff, ]

  # Build forecast dates
  last_date <- max(data$date)
  fcast_dates <- seq.Date(last_date + 90, by="3 months", length.out=horizon)

  fcast_df <- data.frame(
    date    = fcast_dates,
    mean    = res$mean,
    lo80    = res$lower80,
    hi80    = res$upper80,
    lo95    = res$lower95,
    hi95    = res$upper95
  )

  # ETS overlay
  if (show_ets) {
    ts_hist <- ts(data$value, start=c(data$year[1],data$quarter[1]), frequency=4)
    ets_fc  <- tryCatch(
      as.numeric(forecast(ets(ts_hist), h=horizon)$mean),
      error=function(e) rep(NA, horizon)
    )
    fcast_df$ets_mean <- ets_fc
  }

  p <- ggplot() +
    # Recession shading
    geom_rect(data=data.frame(xmin=as.Date("2001-04-01"),xmax=as.Date("2001-12-31"),ymin=-Inf,ymax=Inf),
              aes(xmin=xmin,xmax=xmax,ymin=ymin,ymax=ymax), fill="gray80", alpha=0.4, inherit.aes=FALSE) +
    geom_rect(data=data.frame(xmin=as.Date("2007-12-01"),xmax=as.Date("2009-06-30"),ymin=-Inf,ymax=Inf),
              aes(xmin=xmin,xmax=xmax,ymin=ymin,ymax=ymax), fill="gray80", alpha=0.4, inherit.aes=FALSE) +
    geom_rect(data=data.frame(xmin=as.Date("2020-01-01"),xmax=as.Date("2020-06-30"),ymin=-Inf,ymax=Inf),
              aes(xmin=xmin,xmax=xmax,ymin=ymin,ymax=ymax), fill="gray80", alpha=0.4, inherit.aes=FALSE)

  if (show_ci) {
    p <- p +
      geom_ribbon(data=fcast_df, aes(x=date, ymin=lo95, ymax=hi95), fill="#605ca8", alpha=0.15) +
      geom_ribbon(data=fcast_df, aes(x=date, ymin=lo80, ymax=hi80), fill="#605ca8", alpha=0.25)
  }

  if (show_ets && "ets_mean" %in% names(fcast_df)) {
    p <- p + geom_line(data=fcast_df, aes(x=date, y=ets_mean),
                       color="#27ae60", linetype="dashed", size=1,
                       na.rm=TRUE) +
             annotate("text", x=max(fcast_dates), y=tail(fcast_df$ets_mean[!is.na(fcast_df$ets_mean)],1),
                      label=" ETS", color="#27ae60", hjust=0, size=3.5, na.rm=TRUE)
  }

  if (show_actual) {
    p <- p + geom_line(data=hist, aes(x=date, y=value), color="#2c3e50", size=1)
  }

  p <- p +
    geom_line(data=fcast_df, aes(x=date, y=mean), color="#605ca8", size=1.2, linetype="solid") +
    geom_vline(xintercept=as.numeric(last_date), linetype="dotted", color="#888", size=0.8) +
    annotate("text", x=last_date, y=Inf, label=" Forecast →",
             hjust=0, vjust=1.5, color="#605ca8", size=3.5) +
    annotate("text", x=last_date - 30, y=Inf, label="← History",
             hjust=1, vjust=1.5, color="#888", size=3.5) +
    annotate("text", x=as.Date("2001-07-01"), y=-Inf,
             label="Recession\n(shaded)", vjust=-0.5, color="gray50", size=2.8) +
    scale_y_continuous(labels=function(x) paste0(x,"%")) +
    labs(x=NULL, y=INDICATOR_LABELS[[indicator]],
         caption="Shaded areas = NBER recessions | Gray band = 95% CI | Dark band = 80% CI") +
    theme_minimal(base_size=13) +
    theme(panel.grid.minor=element_blank())

  p
}

# ── plot_decomposition() ──────────────────────────────────────
plot_decomposition <- function(ts_data, indicator) {
  tryCatch({
    decomp <- stl(ts_data, s.window="periodic", robust=TRUE)
    autoplot(decomp) +
      labs(title=NULL) +
      theme_minimal(base_size=11) +
      theme(panel.grid.minor=element_blank())
  }, error=function(e) {
    ggplot() +
      annotate("text", x=0.5, y=0.5, label="Insufficient data for decomposition",
               size=5, color="#888") +
      theme_void()
  })
}

# ── plot_fitted() ─────────────────────────────────────────────
plot_fitted <- function(res, data, indicator) {
  n_fit  <- length(res$fitted)
  n_data <- nrow(data)
  offset <- n_data - n_fit

  df <- data.frame(
    date   = data$date[(offset+1):n_data],
    actual = data$value[(offset+1):n_data],
    fitted = res$fitted
  )

  ggplot(df) +
    geom_line(aes(x=date, y=actual), color="#2c3e50", size=0.9, alpha=0.8) +
    geom_line(aes(x=date, y=fitted), color="#605ca8", size=0.9, linetype="dashed") +
    scale_y_continuous(labels=function(x) paste0(x,"%")) +
    labs(x=NULL, y=INDICATOR_LABELS[[indicator]],
         caption="Black = actual | Purple dashed = model fitted values") +
    theme_minimal(base_size=12) +
    theme(panel.grid.minor=element_blank())
}

# ── compute_recession_signals() ───────────────────────────────
compute_recession_signals <- function() {
  list(
    list(name="Yield Curve (10yr−2yr)", value="0.31%",
         color="yellow", interpretation="Steepening — historically benign"),
    list(name="Unemployment Trend", value="3.9% ↑",
         color="yellow", interpretation="Slight uptick — monitor closely"),
    list(name="GDP Growth", value="3.0% (Q1 2024)",
         color="green",  interpretation="Healthy expansion"),
    list(name="Inflation (CPI)", value="3.4% YoY",
         color="yellow", interpretation="Above 2% target — still elevated"),
    list(name="Fed Funds Rate", value="5.25–5.50%",
         color="yellow", interpretation="Restrictive policy — watch for cuts"),
    list(name="Recession Probability", value="18%",
         color="green",  interpretation="Low probability, 12-month horizon")
  )
}

# ── plot_yield_curve() ────────────────────────────────────────
plot_yield_curve <- function() {
  d <- YIELD_SPREAD_DATA

  ggplot(d, aes(x=date, y=value)) +
    geom_rect(data=d[d$recession==1,], aes(xmin=date, xmax=date+90, ymin=-Inf, ymax=Inf),
              fill="pink", alpha=0.5, inherit.aes=FALSE) +
    geom_line(color="#2c3e50", size=0.9) +
    geom_hline(yintercept=0, linetype="dashed", color="#e74c3c", size=0.9) +
    geom_area(aes(fill=value<0), alpha=0.25) +
    scale_fill_manual(values=c("TRUE"="#e74c3c","FALSE"="#27ae60"), guide="none") +
    annotate("text", x=min(d$date)+300, y=-1.3,
             label="Inversion (below 0)\nPredicts recession", color="#e74c3c", size=3.2) +
    labs(x=NULL, y="Spread (percentage points)",
         caption="Pink = NBER recession periods") +
    theme_minimal(base_size=12) +
    theme(panel.grid.minor=element_blank())
}

# ── plot_leading_index() ──────────────────────────────────────
plot_leading_index <- function() {
  d <- LEADING_INDEX

  ggplot(d, aes(x=date, y=value)) +
    geom_rect(data=d[d$recession==1,], aes(xmin=date, xmax=date+90, ymin=-Inf, ymax=Inf),
              fill="pink", alpha=0.5, inherit.aes=FALSE) +
    geom_line(color="#e67e22", size=1) +
    geom_hline(yintercept=mean(d$value), linetype="dashed", color="#888") +
    labs(x=NULL, y="Index Level",
         caption="Leading indicator composite index | Pink = recessions") +
    theme_minimal(base_size=12) +
    theme(panel.grid.minor=element_blank())
}

# ── plot_recession_probability() ─────────────────────────────
plot_recession_probability <- function() {
  d <- RECESSION_PROB
  d$value <- pmax(0, pmin(1, d$value))

  ggplot(d, aes(x=date, y=value)) +
    geom_area(fill="#e74c3c", alpha=0.2) +
    geom_line(color="#e74c3c", size=1) +
    geom_hline(yintercept=0.30, linetype="dashed", color="#c0392b", alpha=0.8) +
    annotate("text", x=max(d$date), y=0.31,
             label=" 30% threshold", color="#c0392b", hjust=1, size=3.2) +
    scale_y_continuous(labels=percent_format(), limits=c(0,1)) +
    labs(x=NULL, y="Recession Probability",
         caption="Probit model: P(recession) based on yield spread & unemployment") +
    theme_minimal(base_size=12) +
    theme(panel.grid.minor=element_blank())
}

# ── plot_indicator_correlation() ─────────────────────────────
plot_indicator_correlation <- function() {
  combined <- data.frame(
    GDP          = ECONOMIC_DATA$gdp$value,
    CPI          = ECONOMIC_DATA$cpi$value,
    Unemployment = ECONOMIC_DATA$unemployment$value,
    Fed_Rate     = ECONOMIC_DATA$fed_rate$value,
    Yield_Spread = YIELD_SPREAD_DATA$value
  )

  n <- min(sapply(combined, length))
  combined <- combined[1:n, ]

  cor_mat <- cor(combined, use="complete.obs")
  cor_df  <- as.data.frame(as.table(cor_mat))
  names(cor_df) <- c("Var1","Var2","Corr")

  ggplot(cor_df, aes(x=Var1, y=Var2, fill=Corr)) +
    geom_tile(color="white", size=0.5) +
    geom_text(aes(label=round(Corr,2)), size=4, fontface="bold") +
    scale_fill_gradient2(low="#2980b9", mid="white", high="#e74c3c",
                         midpoint=0, limits=c(-1,1), name="Correlation") +
    labs(x=NULL, y=NULL) +
    theme_minimal(base_size=12) +
    theme(axis.text.x=element_text(angle=35, hjust=1),
          panel.grid=element_blank())
}

# ── plot_gdp_scatter() ────────────────────────────────────────
plot_gdp_scatter <- function(selected) {
  n <- min(nrow(ECONOMIC_DATA$gdp), nrow(ECONOMIC_DATA$cpi),
           nrow(ECONOMIC_DATA$unemployment), nrow(ECONOMIC_DATA$fed_rate))

  df <- data.frame(
    GDP          = ECONOMIC_DATA$gdp$value[1:n],
    CPI          = ECONOMIC_DATA$cpi$value[1:n],
    Unemployment = ECONOMIC_DATA$unemployment$value[1:n],
    Fed_Rate     = ECONOMIC_DATA$fed_rate$value[1:n]
  )

  others <- c("CPI","Unemployment","Fed_Rate")

  plots <- lapply(others, function(var) {
    ggplot(df, aes_string(x=var, y="GDP")) +
      geom_point(color="#605ca8", alpha=0.5, size=1.5) +
      geom_smooth(method="lm", se=TRUE, color="#e74c3c", size=0.8) +
      labs(x=var, y="GDP Growth (%)") +
      theme_minimal(base_size=10) +
      theme(panel.grid.minor=element_blank())
  })

  # Combine into grid using patchwork if available, else return first
  tryCatch({
    library(patchwork)
    plots[[1]] / plots[[2]] / plots[[3]]
  }, error=function(e) plots[[1]])
}
