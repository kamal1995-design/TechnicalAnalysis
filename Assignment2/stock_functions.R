# Load required packages
library(quantmod)
library(TTR)

# Read stock symbols from the portfolio file
stocks <- readLines("portfolio.txt")

# Display stock symbols
print(stocks)

# Function to load historical stock data
load_stock_data <- function() {
  
  stocks <- readLines("portfolio.txt")
  stock_list <- list()
  
  for (symbol in stocks) {
    
    data <- getSymbols(symbol,
                       src = "yahoo",
                       from = "2025-01-01",
                       to = "2026-01-01",
                       auto.assign = FALSE)
    
    stock_list[[symbol]] <- data.frame(
      Date = as.Date(index(data)),
      Open = as.numeric(Op(data)),
      High = as.numeric(Hi(data)),
      Low = as.numeric(Lo(data)),
      Close = as.numeric(Cl(data)),
      Volume = as.numeric(Vo(data)),
      Adjusted = as.numeric(Ad(data))
    )
  }
  
  return(stock_list)
}

# Load stock data
stock_data <- load_stock_data()

# Display imported stock names
print(names(stock_data))

# Display first six rows of Apple stock data
head(stock_data$AAPL)

# Check the data frames
print(sapply(stock_data, is.data.frame))

# Check the number of records for each stock
print(sapply(stock_data, nrow))

# Function to calculate stock statistics
calculate_statistics <- function(data) {
  
  # Remove missing closing prices
  data <- data[!is.na(data$Close), ]
  prices <- data$Close
  
  # Calculate mode
  frequency <- table(round(prices, 2))
  
  if (max(frequency) == 1) {
    mode_price <- "No mode"
  } else {
    mode_price <- paste(
      names(frequency)[frequency == max(frequency)],
      collapse = ", "
    )
  }
  
  # Calculate 20-day moving average
  moving_average <- SMA(prices, n = 20)
  
  # Store statistical results
  results <- data.frame(
    Mean = round(mean(prices), 2),
    Mode = mode_price,
    Median = round(median(prices), 2),
    Standard_Deviation = round(sd(prices), 2),
    Moving_Average = round(tail(moving_average, 1), 2)
  )
  
  return(list(
    summary = results,
    moving_average = data.frame(
      Date = data$Date,
      Close = prices,
      MA20 = moving_average
    )
  ))
}

# Test statistics for Apple stock
apple_results <- calculate_statistics(stock_data$AAPL)

print(apple_results$summary)

# Calculate statistics for all stocks
all_results <- list()

for (symbol in names(stock_data)) {
  all_results[[symbol]] <- calculate_statistics(stock_data[[symbol]])
}

# Display results for each stock
for (symbol in names(all_results)) {
  print(symbol)
  print(all_results[[symbol]]$summary)
}