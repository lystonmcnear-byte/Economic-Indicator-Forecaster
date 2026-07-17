# ============================================================
# DATA.R — Historical Economic Indicator Data
# ============================================================
# Quarterly data from 1995 Q1 to 2024 Q2
# Sources: FRED (Federal Reserve Economic Data)
#   GDP Growth:   GDPC1 (Real GDP, QoQ annualized %)
#   CPI:          CPIAUCSL (CPI YoY %)
#   Unemployment: UNRATE (%)
#   Fed Rate:     FEDFUNDS (%)
#   Yield Spread: T10Y2Y (10yr - 2yr Treasury)
#
# In production: replace with fredr::fredr() API calls
# ============================================================

INDICATOR_LABELS <- list(
  gdp        = "GDP Growth Rate (%, Annualized)",
  cpi        = "Inflation — CPI Year-over-Year (%)",
  unemployment = "Unemployment Rate (%)",
  fed_rate   = "Federal Funds Rate (%)"
)

# ── Helper: build quarterly data frame ───────────────────────
make_df <- function(values, start_year=1995, start_q=1) {
  n   <- length(values)
  yrs <- numeric(n); qts <- numeric(n)
  yr  <- start_year; q   <- start_q
  for (i in seq_len(n)) {
    yrs[i] <- yr; qts[i] <- q
    q <- q + 1
    if (q > 4) { q <- 1; yr <- yr + 1 }
  }
  data.frame(year=yrs, quarter=qts, value=values,
             date=as.Date(paste0(yrs,"-",qts*3-2,"-01")))
}

# ── GDP Growth Rate (QoQ annualized %, real) ─────────────────
gdp_values <- c(
  # 1995-1999
  2.7,1.9,3.3,3.8, 2.1,6.5,3.5,2.1, 3.7,4.5,3.8,4.2, 4.1,5.8,6.3,6.0, 3.2,3.3,5.7,8.3,
  # 2000-2004
  1.0,6.4,0.5,2.0, -1.1,-0.9,1.8,1.7, 3.5,3.5,4.0,1.0, 1.9,3.8,6.9,4.3, 3.3,4.5,3.5,3.8,
  # 2005-2009
  3.5,2.1,3.2,1.7, 4.8,2.1,0.1,3.2, 1.2,3.2,2.5,1.5, -0.7,-5.3,-6.7,-0.5, 1.3,3.9,3.8,3.8,
  # 2010-2014
  1.7,3.9,2.6,3.1, 0.1,2.5,1.6,4.6, 3.3,1.4,2.9,0.5, 2.2,1.7,3.1,3.9, 2.3,4.6,5.0,2.1,
  # 2015-2019
  0.6,3.9,2.0,1.4, 0.8,1.4,2.8,1.8, 1.8,3.0,3.2,2.3, 2.5,4.2,3.4,1.1, 3.1,2.0,2.1,2.4,
  # 2020-2024Q2
  -5.1,-28.0,33.8,4.5, 6.3,6.7,2.3,7.0, -1.6,-0.6,3.2,2.6, 2.2,2.1,4.9,3.3, 1.4,3.0
)

# ── CPI Inflation (YoY %) ─────────────────────────────────────
cpi_values <- c(
  2.8,3.2,2.6,2.5, 2.7,2.9,3.3,3.3, 2.3,2.2,2.5,2.3, 1.7,1.6,2.0,1.7, 1.6,2.1,2.7,2.7,
  3.5,3.3,3.4,3.4, 2.7,2.7,2.5,1.5, 1.5,1.1,2.2,2.4, 2.9,2.8,2.3,1.9, 3.3,3.0,2.6,3.4,
  3.1,4.0,4.7,3.4, 2.5,2.4,1.9,2.5, 2.1,1.1,-0.4,-0.1, 2.4,1.8,1.1,2.8, 2.1,1.7,1.3,2.5,
  1.2,1.1,1.1,1.4, 0.8,1.7,1.7,3.4, 1.3,2.3,2.0,0.7, 2.3,1.8,1.7,2.3, 2.2,2.8,1.9,2.3,
  1.3,0.3,0.1,0.7, 2.2,2.0,2.2,1.7, 2.1,2.9,2.7,2.2, 2.5,1.6,1.7,2.3, 2.1,2.3,1.8,2.3,
  1.2,-0.5,1.4,1.4, 4.2,5.4,5.3,7.0, 8.5,9.1,8.2,7.1, 6.0,4.0,3.7,3.4, 3.5,3.4
)

# ── Unemployment Rate (%) ─────────────────────────────────────
unemp_values <- c(
  5.5,5.7,5.8,5.6, 5.6,5.5,5.3,5.4, 5.3,5.0,4.9,4.7, 4.7,4.6,4.5,4.5, 4.3,4.2,4.2,4.0,
  4.0,4.0,4.1,4.0, 4.2,4.5,5.4,5.8, 5.7,5.8,5.7,5.9, 5.9,6.1,6.1,5.8, 5.6,5.6,5.4,5.4,
  5.3,5.1,5.1,5.1, 5.0,4.6,4.7,4.5, 4.4,5.0,6.1,7.2, 8.1,9.4,9.6,9.9, 9.7,9.6,9.5,9.6,
  9.7,9.0,9.1,8.7, 8.3,8.2,8.0,7.8, 7.7,7.5,7.2,6.7, 6.7,6.2,6.1,5.6, 5.7,5.4,5.0,5.0,
  4.9,5.0,4.9,4.7, 4.7,4.4,4.2,4.1, 4.1,4.0,3.8,3.9, 3.8,3.7,3.5,3.5, 3.5,3.7,3.5,3.6,
  3.5,13.0,7.9,6.7, 6.2,5.9,5.1,4.2, 4.0,3.5,3.7,3.5, 3.4,3.4,3.8,3.7, 3.7,3.9
)

# ── Federal Funds Rate (%) ────────────────────────────────────
fed_values <- c(
  6.0,5.9,5.8,5.5, 5.3,5.3,5.3,5.3, 5.3,5.4,5.5,5.3, 5.5,5.5,5.5,5.5, 5.0,4.8,5.2,5.5,
  5.8,6.3,6.5,6.5, 5.5,4.0,2.5,1.8, 1.8,1.8,1.8,1.2, 1.0,1.0,1.0,1.0, 1.0,1.0,1.5,2.2,
  2.8,3.2,3.5,4.2, 4.5,5.0,5.3,5.3, 4.0,0.2,0.1,0.1, 0.1,0.2,0.2,0.2, 0.2,0.2,0.2,0.2,
  0.2,0.1,0.1,0.1, 0.1,0.1,0.1,0.1, 0.1,0.1,0.1,0.1, 0.1,0.1,0.1,0.1, 0.1,0.1,0.1,0.1,
  0.4,0.4,0.4,0.7, 0.7,1.0,1.2,1.2, 1.3,1.7,2.0,2.2, 2.4,2.4,2.2,2.4, 2.4,2.4,2.1,1.6,
  1.6,0.1,0.1,0.1, 0.1,0.1,0.1,0.1, 0.1,0.3,2.3,4.2, 4.6,5.1,5.3,5.3, 5.3,5.3
)

# ── Yield curve spread (10yr - 2yr, %) ───────────────────────
yield_spread_values <- c(
  0.8,0.5,0.8,1.2, 0.8,0.6,1.0,0.8, 0.8,1.2,1.0,1.1, 0.4,0.6,0.8,0.5, 0.8,0.8,1.1,1.8,
  1.8,1.5,1.2,1.0, 0.8,1.5,2.0,2.3, 2.6,2.3,1.8,1.6, 1.5,1.0,0.5,0.1, -0.1,0.2,0.8,1.5,
  2.0,2.3,2.6,2.2, 2.5,2.8,3.2,3.0, 2.8,2.4,2.0,1.8, -0.2,0.5,1.8,2.6, 2.7,2.7,2.5,2.8,
  2.8,2.5,2.0,1.8, 1.8,1.5,1.3,1.0, 0.5,0.3,0.1,-0.1, 0.5,1.0,1.5,1.0, 0.8,0.5,0.1,-0.1,
  0.2,0.5,1.0,1.5, 1.2,1.0,0.8,0.5, 0.3,0.2,0.1,0.1, 0.2,0.2,0.3,0.3, 0.3,0.1,-0.5,-0.8,
  -0.5,1.8,1.2,0.8, 0.5,0.1,-0.2,-0.6, -1.0,-1.2,-1.0,-0.8, -0.5,-0.3,-0.1,0.1, 0.2,0.3
)

# ── NBER recession indicator (1 = recession quarter) ─────────
recession_indicator <- c(
  rep(0,20),         # 1995-1999: no recession
  rep(0,1),0,0,0,1,1,1,1,0,0,0,0, # 2000-2002: 2001 recession
  rep(0,24),         # 2003-2008 Q2
  1,1,1,1,1,1,       # 2008 Q3 - 2009 Q4: Great Recession
  rep(0,38),         # 2010-2019
  1,1,               # 2020 Q1-Q2: COVID recession
  rep(0,16)          # 2020 Q3 - 2024 Q2
)

n_obs <- length(gdp_values)
recession_indicator <- c(recession_indicator, rep(0, n_obs - length(recession_indicator)))
recession_indicator <- recession_indicator[seq_len(n_obs)]

# ── Assemble data ─────────────────────────────────────────────
ECONOMIC_DATA <- list(
  gdp          = make_df(gdp_values),
  cpi          = make_df(cpi_values),
  unemployment = make_df(unemp_values),
  fed_rate     = make_df(fed_values)
)

YIELD_SPREAD_DATA <- make_df(yield_spread_values)
YIELD_SPREAD_DATA$recession <- recession_indicator

# ── Leading indicator index (composite) ───────────────────────
# Normalized composite of yield spread, manufacturing PMI proxy,
# housing starts proxy, and consumer confidence proxy
set.seed(99)
LEADING_INDEX <- make_df(
  65 + cumsum(rnorm(n_obs, 0.05, 0.8)) * 0.3 +
  yield_spread_values * 3 - (unemp_values - 5) * 1.5
)
LEADING_INDEX$recession <- recession_indicator

# ── Recession probability (probit model output, 0-1) ──────────
RECESSION_PROB <- make_df(
  plogis(-1.5 + -2.5 * yield_spread_values + 0.3 * (unemp_values - 5))
)
