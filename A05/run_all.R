# Runs every indicator on the sample data from the assignment.
# Set the working directory to this folder, then: source("run_all.R")
for (f in c("sma.R", "ema.R", "macd.R", "stdev.R", "linreg.R",
            "rsi.R", "stoch_rsi.R", "crossover.R", "crossunder.R")) source(f)

data <- c(10, 12, 15, 20, 18, 22, 25, 24, 21)
cat("SMA (3):\n");   print(round(sma(data, 3), 4))
cat("EMA (3):\n");   print(round(ema(data, 3), 4))
cat("MACD (3,5,2):\n"); print(lapply(macd(c(100, 105, 110, 115, 120, 125, 130), 3, 5, 2), round, 4))
cat("stdev:\n");     print(round(stdev(data), 4))
cat("linreg (length 5, offset 0):\n"); print(lapply(linreg(data, 5, 0), round, 4))

rsi_data <- c(45, 50, 48, 55, 52, 49, 58, 60, 65, 62)
cat("RSI (5):\n");   print(round(rsi(rsi_data, 5), 2))
cat("StochRSI (5,3,3):\n"); print(lapply(stoch_rsi(rsi_data, 5, 3, 3), round, 4))

arr1 <- c(10, 12, 15, 20, 18, 22, 25, 24, 21)
arr2 <- c(18, 20, 22, 18, 15, 12, 10, 11, 13)
cat("Crossover:\n");  print(crossover(arr1, arr2))
cat("Crossunder:\n"); print(crossunder(arr1, arr2))
