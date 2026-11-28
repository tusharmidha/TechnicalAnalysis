# Crossunder signals
# Implemented with base R only, following the course template and pseudocode.
#
# arr1, arr2 : numeric vectors of the same length
# Returns: character vector, "True" where arr1 crosses under arr2, otherwise "False".
#          The first element is "None" because there is no previous point.

crossunder <- function(arr1, arr2) {
  # Check if the length of both arrays is the same
  if (length(arr1) != length(arr2)) {
    stop("Both arrays should have the same length")
  }

  # Initialize a vector to store the crossunder signals
  crossunder_signals <- character(length(arr1))
  crossunder_signals[1] <- "None"

  # Check for crossunder signals at each data point
  for (i in seq_along(arr1)[-1]) {
    if (arr1[i] < arr2[i] && arr1[i - 1] >= arr2[i - 1]) {
      crossunder_signals[i] <- "True"
    } else {
      crossunder_signals[i] <- "False"
    }
  }

  return(crossunder_signals)
}
