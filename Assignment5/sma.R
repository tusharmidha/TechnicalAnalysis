# Simple Moving Average (SMA)
# Implemented with base R only, following the course template and pseudocode.
#
# data   : numeric vector
# period : number of points in each window
# Returns: numeric vector of length(data) - period + 1 (one value per full window)

sma <- function(data, period) {
  # Check if the length of data is less than the specified period
  if (length(data) < period) {
    stop("Data length should be greater than or equal to the period")
  }

  # Initialize a vector to store the SMA values
  sma_values <- numeric(0)

  # Calculate SMA for each window of 'period' data points
  for (i in 1:(length(data) - period + 1)) {
    current_window <- data[i:(i + period - 1)]   # the current window
    mean_value <- sum(current_window) / period   # window sum divided by period
    sma_values[i] <- mean_value                  # store the window mean
  }

  return(sma_values)
}
