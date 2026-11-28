# Assignment 6: Technical Analysis using R, Visualization Phase

**Name:** Tushar Midha
**Course:** BDA400 Data Science Tools and Techniques
**Assignment title:** Technical Analysis using R, Visualization Phase
**Repository:** https://github.com/tusharmidha/TechnicalAnalysis/tree/main/Assignment6

## Project description
An interactive portfolio dashboard built with R Shiny, ggplot2 and quantmod. It downloads stock data from Yahoo Finance for the portfolio from Assignment 2 (AAPL, MSFT, GOOGL, AMZN, NVDA, or any typed symbol) and shows it as a candlestick, line or area chart for daily, weekly or monthly bars and any date range.

Technical indicators from Assignment 5 (moving averages, RSI and MACD) can each be switched on or off. A moving average crossover trading rule creates Buy, Sell and Hold signals, and the Buy and Sell bars are annotated on the chart. The moving average windows, RSI period, MACD periods and an optional RSI filter are all adjustable.

## How to run
1. Open R or RStudio and set the working directory to this folder.
2. Run `shiny::runApp("TusharMidha_BDA400_Assignment6.R")`. Missing packages (shiny, ggplot2, quantmod) are installed automatically.
3. An internet connection is needed to download the data from Yahoo Finance.

## Files
- `TusharMidha_BDA400_Assignment6.R`: the full dashboard, in four sections that match the assignment steps.
