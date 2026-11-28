# Stochastic RSI (StochRSI)
# Implemented with base R only. Uses rsi() from rsi.R and sma() from sma.R.
#
# data     : numeric vector of prices
# period   : period for the RSI
# k_period : period of the SMA that gives the %K line
# d_period : period of the SMA of %K that gives the %D line
# Returns: list(k_line, d_line)

if (!exists("rsi", mode = "function")) source("rsi.R")
if (!exists("sma", mode = "function")) source("sma.R")

stoch_rsi <- function(data, period, k_period, d_period) {
  # Calculate the RSI
  rsi_values <- rsi(data, period)

  # Calculate the StochRSI: normalize RSI between its lowest and highest value
  if (all(is.na(rsi_values))) {
    # Not enough data for any RSI value: nothing to normalize
    k_values <- rsi_values
  } else {
    min_rsi  <- min(rsi_values, na.rm = TRUE)
    max_rsi  <- max(rsi_values, na.rm = TRUE)
    k_values <- (rsi_values - min_rsi) / (max_rsi - min_rsi)
  }

  # Calculate the %K line (SMA of the StochRSI)
  k_line <- sma(k_values, k_period)

  # Calculate the %D line (SMA of %K)
  d_line <- sma(k_line, d_period)

  # Return the %K and %D lines as a list
  result <- list(k_line = k_line, d_line = d_line)
  return(result)
}
