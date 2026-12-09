# Part H: Time-series forecasting
# Input: data/processed/d3_clean.csv
# Serye: unemployment rate ng Pilipinas, quarterly, Q2 2005 hanggang Q4 2026

library(tidyverse)
library(forecast)

set.seed(2027)

d3 <- read_csv("data/processed/d3_clean.csv", show_col_types = FALSE) |>
  arrange(period)

# 1. Gawing ts object (frequency = 4 para sa quarterly)
d3_ts <- ts(d3$unemployment_rate_pct, start = c(2005, 2), frequency = 4)
print(d3_ts)
print(length(d3_ts))   # dapat 87

# 2. Plot at decomposition: trend, seasonal, random
plot(d3_ts, main = "Unemployment rate ng Pilipinas, quarterly (PSA)",
     ylab = "Unemployment rate (%)")

decomp <- decompose(d3_ts, type = "additive")
plot(decomp)

# 3. Train/test split: huling 4 na quarter (2026) ang test set
train <- window(d3_ts, end = c(2025, 4))
test  <- window(d3_ts, start = c(2026, 1))
print(length(train))   # dapat 83
print(length(test))    # dapat 4

# 4. Tatlong model
fc_snaive <- snaive(train, h = 4)                  # baseline
fc_ets    <- forecast(ets(train), h = 4)           # exponential smoothing
fc_arima  <- forecast(auto.arima(train), h = 4)    # ARIMA

# 5. Ikumpara sa test set: RMSE at MAPE
acc_tab <- tibble(
  model = c("snaive", "ets", "auto.arima"),
  RMSE  = c(accuracy(fc_snaive, test)["Test set", "RMSE"],
            accuracy(fc_ets, test)["Test set", "RMSE"],
            accuracy(fc_arima, test)["Test set", "RMSE"]),
  MAPE  = c(accuracy(fc_snaive, test)["Test set", "MAPE"],
            accuracy(fc_ets, test)["Test set", "MAPE"],
            accuracy(fc_arima, test)["Test set", "MAPE"])
) |>
  mutate(across(where(is.numeric), ~ round(.x, 2)))
print(acc_tab)

best <- acc_tab$model[which.min(acc_tab$RMSE)]
cat("Pinakamahusay na model (pinakamababang test RMSE):", best, "\n")

# 6. Residual check ng pinakamahusay na model (Ljung-Box test)
best_fit <- switch(best,
                   snaive     = snaive(train),
                   ets        = ets(train),
                   auto.arima = auto.arima(train))
checkresiduals(best_fit)

# 7. Refit sa buong serye at mag-forecast ng 12 quarter (80% at 95% intervals)
full_fc <- switch(best,
                  snaive     = snaive(d3_ts, h = 12),
                  ets        = forecast(ets(d3_ts), h = 12),
                  auto.arima = forecast(auto.arima(d3_ts), h = 12))
print(full_fc)

autoplot(full_fc) +
  labs(title = "Forecast ng unemployment rate, 12 quarter (2027)",
       x = "Taon", y = "Unemployment rate (%)",
       caption = "Source: PSA, Rates Key Employment Indicators")