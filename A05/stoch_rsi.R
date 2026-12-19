# Stochastic RSI (StochRSI)
if (!exists("rsi")) source("rsi.R")   # uses rsi()
if (!exists("sma")) source("sma.R")   # uses sma()

stoch_rsi <- function(data, period, k_period, d_period) {
  # Calculate the RSI
  rsi_values <- rsi(data, period)
  # Calculate the StochRSI (normalize RSI between 0 and 1)
  if (all(is.na(rsi_values))) {
    k_values <- rsi_values            # not enough data: stays NA
  } else {
    min_rsi <- min(rsi_values, na.rm = TRUE)
    max_rsi <- max(rsi_values, na.rm = TRUE)
    if (max_rsi == min_rsi) {
      k_values <- ifelse(is.na(rsi_values), NA, 0)   # flat RSI: avoid divide by zero
    } else {
      k_values <- (rsi_values - min_rsi) / (max_rsi - min_rsi)
    }
  }
  # Calculate the %K line (StochRSI smoothed with SMA)
  k_line <- sma(k_values, k_period)
  # Calculate the %D line (3-day simple moving average of %K)
  d_line <- sma(k_line, d_period)
  # Return the %K and %D lines as a list
  result <- list(k_line = k_line, d_line = d_line)
  return(result)
}
