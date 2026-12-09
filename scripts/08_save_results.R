# Part 8: Save model results for the dashboard
# Inputs: data/processed/analysis_data.csv, d3_clean.csv
# Outputs: model_coefficients.csv, logistic_metrics.csv,
#          confusion_matrix.csv, forecast_table.csv

library(tidyverse)
library(forecast)
library(caret)
library(pROC)

d <- read_csv("data/processed/analysis_data.csv", show_col_types = FALSE) |>
  mutate(year_f = factor(year))

# ---- Multiple regression m3 (same split as the report) ----
set.seed(2027)
idx <- sample(seq_len(nrow(d)), size = round(0.7 * nrow(d)))

d_pov2 <- d |>
  filter(!is.na(poverty_incidence_families_pct)) |>
  mutate(year_f = droplevels(year_f))
idx2 <- sample(seq_len(nrow(d_pov2)), size = round(0.7 * nrow(d_pov2)))
tr2  <- d_pov2[idx2, ]

m3 <- lm(unemployment_rate_pct ~ lfpr_pct + pop_15plus_thousands +
           underemployment_rate_pct + poverty_incidence_families_pct + year_f,
         data = tr2)

coef_tab <- as.data.frame(summary(m3)$coefficients) |>
  rownames_to_column("term") |>
  rename(estimate = Estimate, std_error = `Std. Error`,
         t_value = `t value`, p_value = `Pr(>|t|)`)
write_csv(coef_tab, "data/processed/model_coefficients.csv")

# ---- Logistic regression (same split as the report) ----
set.seed(2027)
idx_l   <- sample(seq_len(nrow(d)), size = round(0.7 * nrow(d)))
train_l <- d[idx_l, ]
test_l  <- d[-idx_l, ]

m_log <- glm(high_unemployment ~ lfpr_pct + pop_15plus_thousands +
               underemployment_rate_pct,
             family = binomial, data = train_l)

prob   <- predict(m_log, newdata = test_l, type = "response")
pred   <- factor(ifelse(prob > 0.5, 1, 0), levels = c(0, 1))
actual <- factor(test_l$high_unemployment, levels = c(0, 1))
cm     <- confusionMatrix(pred, actual, positive = "1")

logit_metrics <- tibble(
  metric = c("Accuracy", "Sensitivity", "Specificity", "Precision", "AUC"),
  value  = c(cm$overall["Accuracy"],
             cm$byClass["Sensitivity"],
             cm$byClass["Specificity"],
             cm$byClass["Pos Pred Value"],
             as.numeric(auc(roc(actual, prob, quiet = TRUE))))
)
write_csv(logit_metrics, "data/processed/logistic_metrics.csv")

write_csv(as.data.frame(cm$table), "data/processed/confusion_matrix.csv")

# ---- Forecast: ARIMA(0,1,1) on the full series, 12 quarters ----
d3 <- read_csv("data/processed/d3_clean.csv", show_col_types = FALSE) |>
  arrange(period)
d3_ts <- ts(d3$unemployment_rate_pct, start = c(2005, 2), frequency = 4)
full_fc <- forecast(auto.arima(d3_ts), h = 12)

fc_tab <- tibble(
  period  = 2027 + (0:11) / 4,
  quarter = paste(2027 + (0:11) %/% 4, paste0("Q", (0:11) %% 4 + 1)),
  point   = as.numeric(full_fc$mean),
  lo80    = as.numeric(full_fc$lower[, 1]),
  hi80    = as.numeric(full_fc$upper[, 1]),
  lo95    = as.numeric(full_fc$lower[, 2]),
  hi95    = as.numeric(full_fc$upper[, 2])
)
write_csv(fc_tab, "data/processed/forecast_table.csv")

print(logit_metrics)
print(head(fc_tab, 3))