*finApp* 

An opinionated Shiny dashboard for exploring equities and indexes, overlaying technical indicators, and running quick time-series forecasts — all in a clean bs4Dash UI with interactive plotly charts.

Built for fast, no-friction analysis: pick a symbol, visualize price/volume, toggle indicators, compare multiple tickers, and generate baseline forecasts — without leaving the browser.

- Key Features

Symbol catalog (US focus): Curated set of major S&P 500 / NASDAQ tickers and popular indexes (e.g., SPY, QQQ, DIA).

Interactive price charts: Candlestick/line charts with zoom/pan, volume overlay, and tooltips.

Technical indicators: Common studies such as SMA/EMA, RSI, MACD, Bollinger Bands, ATR, etc. (via TTR).

Quick forecasts: Classical models via forecast (ARIMA/ETS). Optional Prophet and XGBoost support if installed.

Performance views: Returns, drawdowns, summary tables (via PerformanceAnalytics).

Compare & watch: Single-asset “focus” view and a multi-asset compare/watchlist flow.

Export & reports: Download tables/plots; optional R Markdown report if rmarkdown is available.

Graceful fallbacks: Optional packages (Prophet, XGBoost, shinyWidgets, rmarkdown) are detected at runtime and features hide if missing.

- Tech Stack

R / Shiny + bs4Dash (UI)

quantmod, xts, TTR (data + indicators)

forecast (ARIMA/ETS), optional prophet, xgboost

plotly (interactive charts), DT (data tables)

tidyverse utilities

- Quick Start
1) Prerequisites

R ≥ 4.3 (RStudio recommended)

System toolchain for packages that compile from source (Rtools on Windows; Xcode CLT on macOS; build-essentials on Linux)

2) Install packages
# Core
install.packages(c(
  "shiny", "bs4Dash", "quantmod", "xts", "TTR",
  "forecast", "PerformanceAnalytics", "plotly", "DT", "tidyverse"
))

# Optional (enable extra features if present)
install.packages(c("shinyWidgets", "rmarkdown"), dependencies = TRUE)

# Prophet & XGBoost are optional and may require toolchains:
# install.packages("prophet")     # see package docs if CRAN/Stan toolchain is needed
# install.packages("xgboost")

3) Run the app
git clone https://github.com/ErenAri/finApp.git
cd finApp
R -e "shiny::runApp('.', launch.browser = TRUE)"


Or open app.R in RStudio and click Run App.

- Configuration

Market data: Pulled via quantmod (e.g., Yahoo Finance). No API keys required for defaults.

Optional deps: If prophet, xgboost, rmarkdown, or shinyWidgets aren’t installed, related UI controls silently hide.

- Screenshots
  
<img width="1918" height="1027" alt="image" src="https://github.com/user-attachments/assets/893e4618-2d75-4b4f-b38a-892cbeb72b2d" />
<img width="1918" height="1028" alt="image" src="https://github.com/user-attachments/assets/3ed09c53-6d39-466d-80d3-dc5b76f889d2" />
<img width="1918" height="1031" alt="image" src="https://github.com/user-attachments/assets/f0866f63-3124-4349-b18f-4dbb299b3c9b" />
<img width="1919" height="1020" alt="image" src="https://github.com/user-attachments/assets/70cb57c3-65d1-442e-8142-b0cde7f80464" />
<img width="1917" height="941" alt="image" src="https://github.com/user-attachments/assets/302fb0a0-644b-4345-86ba-b935537445f4" />
<img width="1917" height="1034" alt="image" src="https://github.com/user-attachments/assets/00c7da4f-3956-4c4b-864a-2be65ea81782" />

![R](https://img.shields.io/badge/R-shiny-blue)



