# BDA400 Assignment 6 – Technical Analysis using R, Visualization Phase

An R Shiny dashboard using Yahoo Finance historical OHLC prices. It supports daily, weekly and monthly aggregation, line, area and candlestick charts, moving averages, RSI, MACD and configurable trading signals. RSI and MACD appear in separate panels to preserve their scales.

## Run locally
1. Install R and RStudio.
2. In the R console run `install.packages(c('shiny','ggplot2','quantmod','TTR','xts'))`.
3. Open app.R and click Run App. Internet access is required for Yahoo Finance.
4. Enter a ticker and dates, then click Fetch / refresh data. Other controls update automatically.

## Trading logic
Default 20/50 SMA crossover: Buy when the short average crosses above the long average, Sell when it crosses below, Hold otherwise. The MA position option implements the comparison example in the assignment. Insufficient history is marked Unavailable. Signals use closing prices and are educational only.

## Verification checklist (run before submitting)
- Load AAPL with the default dates; confirm a price chart and recent signal table appear.
- Switch among Line, Candlestick and Area; switch among Daily, Weekly and Monthly.
- Toggle each indicator and signal labels; change MA periods and rule.
- Try an invalid ticker and invalid MA periods; confirm readable error messages.
- Try MSFT to verify a second ticker. Yahoo Finance is the sole provider.

## Submission
Create a public GitHub repository, upload app.R, README.md and the completed cover page, and commit the files. Copy the public repository URL into the cover page and submit the cover page to the LMS. Verify the URL opens while signed out.
