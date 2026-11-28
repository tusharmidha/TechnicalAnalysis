# Test file for Assignment 5 indicators
# Run from the Assignment5 folder:  source("test_indicators.R")
# Each test prints the result and checks it against an independent expected value
# (hand calculation, or a trusted R function such as sd(), lm() or TTR for SMA).

for (f in c("sma", "ema", "macd", "stdev", "linreg", "rsi", "stoch_rsi",
            "crossover", "crossunder")) source(paste0(f, ".R"))

check <- function(name, ok) {
  cat(sprintf("%-28s %s\n", name, if (isTRUE(ok)) "PASS" else "FAIL"))
  stopifnot(isTRUE(ok))
}

data <- c(10, 12, 15, 20, 18, 22, 25, 24, 21)

# ---- SMA ---------------------------------------------------------------
cat("\nsma(data, 3):\n"); print(sma(data, 3))
check("sma vs TTR::SMA",
      isTRUE(all.equal(sma(data, 3), as.numeric(na.omit(TTR::SMA(data, 3))))))
check("sma error on short data", inherits(try(sma(1:2, 5), silent = TRUE), "try-error"))

# ---- EMA ---------------------------------------------------------------
cat("\nema(data, 3):\n"); print(ema(data, 3))
check("ema vs hand calculation",
      isTRUE(all.equal(ema(data, 3),
        c(10, 11, 13, 16.5, 17.25, 19.625, 22.3125, 23.15625, 22.078125))))

# ---- MACD --------------------------------------------------------------
m <- macd(c(100, 105, 110, 115, 120, 125, 130), 3, 5, 2)
cat("\nmacd(short = 3, long = 5, signal = 2):\n"); print(m)
check("macd_line vs expected",
      isTRUE(all.equal(m$macd_line, c(0, 0.833333, 1.805556, 2.662037, 3.337191, 3.839378, 4.20021), tolerance = 1e-5)))
check("histogram = macd - signal", isTRUE(all.equal(m$histogram, m$macd_line - m$signal_line)))

# ---- Standard deviation ------------------------------------------------
cat("\nstdev(data):", stdev(data), "\n")
check("stdev vs population sd", isTRUE(all.equal(stdev(data), sd(data) * sqrt((length(data) - 1) / length(data)))))

# ---- Linear regression -------------------------------------------------
lr_all <- linreg(data, length(data), 0)
cat("\nlinreg(data, 9, 0): slope =", lr_all$slope, " intercept =", lr_all$intercept, "\n")
fit <- lm(data ~ seq_along(data))
check("linreg vs lm (full series)",
      isTRUE(all.equal(c(lr_all$intercept, lr_all$slope), as.numeric(coef(fit)))))
lr5 <- linreg(data, 5, 0)
cat("linreg(data, 5, 0): slope =", lr5$slope, " intercept =", lr5$intercept, "\n")
check("linreg window values",
      isTRUE(all.equal(c(lr5$slope, lr5$intercept), c(0.7428571, 19.06667), tolerance = 1e-5)))
check("linreg error: length too big", inherits(try(linreg(1:3, 5, 0), silent = TRUE), "try-error"))
check("linreg error: offset too big", inherits(try(linreg(1:9, 3, 3), silent = TRUE), "try-error"))

# ---- RSI ---------------------------------------------------------------
prices <- c(45, 50, 48, 55, 52, 49, 58, 60, 65, 62)
r <- rsi(prices, 5)
cat("\nrsi(prices, 5):\n"); print(r)
check("rsi vs expected",
      isTRUE(all.equal(r, c(NA, NA, NA, NA, NA, 50.526316, 68.92562, 71.835206, 78.210793, 66.859664), tolerance = 1e-5)))
check("rsi within 0 to 100", all(r[!is.na(r)] >= 0 & r[!is.na(r)] <= 100))

# ---- Stochastic RSI ----------------------------------------------------
cat("\nstoch_rsi(prices, 14, 3, 3) (too little data for RSI 14):\n"); print(stoch_rsi(prices, 14, 3, 3))
long_prices <- c(44, 44.3, 44.1, 43.6, 44.3, 44.8, 45.1, 45.4, 45.8, 46.1, 45.9, 46.0,
                 46.4, 46.2, 45.6, 46.3, 46.3, 46.0, 46.0, 46.4, 46.2, 46.7, 46.5, 46.6)
s <- stoch_rsi(long_prices, 5, 3, 3)
cat("\nstoch_rsi(long_prices, 5, 3, 3):\n"); print(s)
valid_k <- s$k_line[!is.na(s$k_line)]
check("stoch_rsi %K within 0 to 1", all(valid_k >= 0 & valid_k <= 1))

# ---- Crossover and crossunder ------------------------------------------
arr1 <- c(10, 12, 15, 20, 18, 22, 25, 24, 21)
arr2 <- c(18, 20, 22, 18, 15, 12, 10, 11, 13)
cat("\ncrossover:\n"); print(crossover(arr1, arr2))
check("crossover vs expected",
      identical(crossover(arr1, arr2),
        c("None", "None", "None", "Up", "None", "None", "None", "None", "None")))
a <- c(20, 18, 15, 12); b <- c(10, 14, 16, 18)
cat("\ncrossunder (own example):\n"); print(crossunder(a, b))
check("crossunder detects the cross",
      identical(crossunder(a, b), c("None", "False", "True", "False")))
check("crossunder error on lengths", inherits(try(crossunder(1:3, 1:4), silent = TRUE), "try-error"))

cat("\nAll tests passed\n")
