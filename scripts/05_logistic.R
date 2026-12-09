# Part F: Logistic regression
# Input: data/processed/analysis_data.csv
# Outcome: high_unemployment (1 = higit sa median ng taon, 0 = hindi)

library(tidyverse)
library(caret)
library(pROC)

set.seed(2027)

d <- read_csv("data/processed/analysis_data.csv", show_col_types = FALSE) |>
  mutate(year_f = factor(year_f))

# Gamitin ang buong 170 rows, dahil walang kailangang D2 variable sa model na ito
# Predictors: lfpr, populasyon, underemployment (lahat galing sa D1)
idx <- sample(seq_len(nrow(d)), size = round(0.7 * nrow(d)))
train <- d[idx, ]
test  <- d[-idx, ]

# Modelo
m_log <- glm(high_unemployment ~ lfpr_pct + pop_15plus_thousands + underemployment_rate_pct,
             family = binomial, data = train)
print(summary(m_log))

# Odds ratio na may 95% CI
print(exp(cbind(OR = coef(m_log), confint(m_log))))

# Prediksyon sa test set, threshold 0.5
prob <- predict(m_log, newdata = test, type = "response")
pred <- factor(ifelse(prob > 0.5, 1, 0), levels = c(0, 1))
actual <- factor(test$high_unemployment, levels = c(0, 1))

cm <- confusionMatrix(pred, actual, positive = "1")
print(cm)

# ROC at AUC (optional, para sa Exemplary)
roc_obj <- roc(actual, prob)
print(auc(roc_obj))