# BDA400 Assignment 6 — Technical Analysis using R (Visualization Phase)

**Student:** Gagandeep Singh  
**Course:** BDA400 — Data Science Tools and Techniques

## Project description
This project is an interactive R Shiny dashboard that retrieves historical stock prices
from Yahoo Finance and visualizes them using line, area, or candlestick charts. Users can
select a ticker, date range, daily/weekly/monthly time frame, moving-average periods,
technical-indicator overlays, and Buy/Sell annotations.

## Files
- `app.R` — complete Shiny dashboard implementation.
- `COVER_PAGE.pdf` — assignment cover page.
- `README.md` — project overview and run instructions.

## Requirements
R and an internet connection. The app installs missing R packages at startup:
`shiny`, `ggplot2`, `quantmod`, `TTR`, `dplyr`, and `DT`.

## Run the dashboard
1. Open `app.R` in RStudio.
2. Click **Run App**, or run `shiny::runApp()` from this project directory.
3. Enter a Yahoo Finance ticker such as `AAPL`, select a date range, and click
   **Fetch / refresh data**.
4. Choose a chart type and toggle Moving Averages, RSI, and MACD. Enable or disable
   Buy/Sell annotations as desired.

## Trading rule
The app uses a short- and long-term simple moving-average crossover. A Buy signal is
generated when the short moving average crosses from at/below to above the long moving
average. A Sell signal is generated when it crosses from at/above to below the long
moving average. Other observations are labelled Hold. The chart annotates crossover
observations when the signal display is enabled.

## Data and interpretation
Yahoo Finance is accessed through `quantmod::getSymbols()`. Historical prices and
technical indicators are for educational analysis only and are not investment advice.
The RSI and MACD are shown in separate panels because their scales differ from the
stock price scale; the moving averages are overlaid on the price chart.

## Repository
Create or use a public GitHub repository, upload these files, and paste its actual URL
into the LMS submission. Do not submit a placeholder repository link.
