# Install packages if not installed
# install.packages("tidyquant")
# install.packages("tidyverse")
# install.packages("TTR")

library(tidyquant)
library(tidyverse)
library(TTR)

# --- A. DATA ACQUISITION ---

ticker_symbol <- "AAPL"
start_date <- "2023-01-01"
end_date <- Sys.Date()

cat("Fetching data for", ticker_symbol, "...\n")

asset_data <- tq_get(
  ticker_symbol,
  get = "stock.prices",
  from = start_date,
  to = end_date
)

# --- B. DATA ANALYTICS ---

analytical_data <- asset_data %>%
  mutate(
    SMA_50 = SMA(close, n = 50),
    SMA_200 = SMA(close, n = 200),
    Daily_Return = close / lag(close) - 1
  ) %>%
  tidyr::drop_na()

cat("\nSummary of Daily Returns:\n")
summary(analytical_data$Daily_Return)

# --- C. DATA VISUALIZATION ---

price_plot <- ggplot(analytical_data, aes(x = date)) +
  geom_line(aes(y = close, color = "Closing Price"), linewidth = 1) +
  geom_line(aes(y = SMA_50, color = "50-Day SMA"), linewidth = 0.8, linetype = "dashed") +
  geom_line(aes(y = SMA_200, color = "200-Day SMA"), linewidth = 0.8) +
  scale_color_manual(
    values = c(
      "Closing Price" = "black",
      "50-Day SMA" = "blue",
      "200-Day SMA" = "red"
    )
  ) +
  theme_minimal() +
  labs(
    title = paste("Price Trend and Moving Averages for", ticker_symbol),
    subtitle = "Analyzing short-term vs long-term momentum",
    x = "Date",
    y = "Price (USD)",
    color = "Legend"
  ) +
  theme(legend.position = "bottom")

print(price_plot)

