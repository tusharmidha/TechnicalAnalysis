# Assignment 5: Technical Analysis using R, Development Phase

Student: Tushar Midha
Course: BDA400 Data Science Tools and Techniques

Nine indicator functions written with base R only (no libraries), one script per indicator.

| File | Function |
|------|----------|
| sma.R | sma(data, period) |
| ema.R | ema(data, period) |
| macd.R | macd(data, short_period, long_period, signal_period) |
| stdev.R | stdev(data) |
| linreg.R | linreg(regressionSource, regressionLength, regressionOffset) |
| rsi.R | rsi(data, period) |
| stoch_rsi.R | stoch_rsi(data, period, k_period, d_period) |
| crossover.R | crossover(arr1, arr2) |
| crossunder.R | crossunder(arr1, arr2) |
| test_indicators.R | Tests for every function |

## How to run
1. Download or clone this folder and open R or RStudio.
2. Set the working directory to this folder, for example `setwd("~/TechnicalAnalysis/Assignment5")`.
3. Run `source("test_indicators.R")`. It loads all nine scripts, prints results, and ends with "All tests passed".
4. To use one function on its own, for example: `source("sma.R"); sma(c(10, 12, 15, 20), 3)`.

`macd.R` loads `ema.R`, and `stoch_rsi.R` loads `rsi.R` and `sma.R`, so keep all files in the same folder.
The only package used anywhere is TTR, and only inside the test file to cross check sma().
