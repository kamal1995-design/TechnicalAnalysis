# Load stock functions and results
source("stock_functions.R")

# Function to display stock data
display_stock_data <- function(stock_data) {
  
  for (symbol in names(stock_data)) {
    View(stock_data[[symbol]], title = symbol)
  }
}

# Display all stock data frames
display_stock_data(stock_data)

# Function to plot stock prices
plot_stock <- function(symbol, all_results) {
  
  data <- all_results[[symbol]]$moving_average
  
  plot(data$Date, data$Close,
       type = "l",
       col = "blue",
       main = paste(symbol, "Stock Price Trend"),
       xlab = "Date",
       ylab = "Stock Price (USD)")
  
  lines(data$Date, data$MA20,
        col = "red")
  
  legend("topleft",
         legend = c("Closing Price", "20-Day Moving Average"),
         col = c("blue", "red"),
         lty = 1)
}

# Plot Apple stock prices
plot_stock("AAPL", all_results)

# Create charts for all stocks
for (symbol in names(all_results)) {
  plot_stock(symbol, all_results)
}