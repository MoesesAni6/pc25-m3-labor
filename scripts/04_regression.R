# Part D: Simple at multiple linear regression
# Input: data/processed/analysis_data.csv
# Y = unemployment_rate_pct

library(tidyverse)
library(car)

set.seed(2027)

d <- read_csv("data/processed/analysis_data.csv", show_col_types = FALSE) |>
  mutate(year_f = factor(year_f))

# ---------- D1: Simple regression (170 rows) ----------

idx <- sample(seq_len(nrow(d)), size = round(0.7 * nrow(d)))
train <- d[idx, ]
test  <- d[-idx, ]

m_simple <- lm(unemployment_rate_pct ~ pop_15plus_thousands, data = train)
print(summary(m_simple))

pred_s <- predict(m_simple, newdata = test)
cat("Simple - Test RMSE:", sqrt(mean((test$unemployment_rate_pct - pred_s)^2)), "\n")
cat("Simple - Test MAE:",  mean(abs(test$unemployment_rate_pct - pred_s)), "\n")

# ---------- D2: Multiple regression (51 rows, may datos ng poverty) ----------

d_pov <- d |>
  filter(!is.na(poverty_incidence_families_pct)) |>
  mutate(year_f = droplevels(year_f))

idx2 <- sample(seq_len(nrow(d_pov)), size = round(0.7 * nrow(d_pov)))
tr2 <- d_pov[idx2, ]
te2 <- d_pov[-idx2, ]

m1 <- lm(unemployment_rate_pct ~ lfpr_pct + pop_15plus_thousands, data = tr2)
m2 <- lm(unemployment_rate_pct ~ lfpr_pct + pop_15plus_thousands +
           underemployment_rate_pct + poverty_incidence_families_pct, data = tr2)
m3 <- lm(unemployment_rate_pct ~ lfpr_pct + pop_15plus_thousands +
           underemployment_rate_pct + poverty_incidence_families_pct + year_f, data = tr2)

# Paghahambing ng mga model
comparison <- tibble(
  model = c("m1", "m2", "m3"),
  adj_r2 = c(summary(m1)$adj.r.squared, summary(m2)$adj.r.squared, summary(m3)$adj.r.squared),
  AIC = c(AIC(m1), AIC(m2), AIC(m3))
)
print(comparison)

# Multicollinearity (dapat VIF < 5)
print(vif(m2))
print(vif(m3))

# Test set: RMSE at MAE para sa bawat model
rmse <- function(actual, pred) sqrt(mean((actual - pred)^2))
mae  <- function(actual, pred) mean(abs(actual - pred))

test_results <- tibble(
  model = c("m1", "m2", "m3"),
  RMSE = c(rmse(te2$unemployment_rate_pct, predict(m1, te2)),
           rmse(te2$unemployment_rate_pct, predict(m2, te2)),
           rmse(te2$unemployment_rate_pct, predict(m3, te2))),
  MAE  = c(mae(te2$unemployment_rate_pct, predict(m1, te2)),
           mae(te2$unemployment_rate_pct, predict(m2, te2)),
           mae(te2$unemployment_rate_pct, predict(m3, te2))))
print(test_results)

print(summary(m2))

# ---------- Katatagan ng model: 50 magkakaibang split ----------

set.seed(2027)
res <- map_dfr(1:50, function(s) {
  set.seed(s)
  idx <- sample(seq_len(nrow(d_pov)), size = round(0.7 * nrow(d_pov)))
  tr <- d_pov[idx, ]
  te <- d_pov[-idx, ]
  
  m2s <- lm(unemployment_rate_pct ~ lfpr_pct + pop_15plus_thousands +
              underemployment_rate_pct + poverty_incidence_families_pct, data = tr)
  m3s <- lm(unemployment_rate_pct ~ lfpr_pct + pop_15plus_thousands +
              underemployment_rate_pct + poverty_incidence_families_pct + year_f, data = tr)
  
  tibble(seed = s,
         rmse_m2 = rmse(te$unemployment_rate_pct, predict(m2s, te)),
         rmse_m3 = rmse(te$unemployment_rate_pct, predict(m3s, te)))
})

print(summary(res[, c("rmse_m2", "rmse_m3")]))
cat("m2 mas mababa ang RMSE sa:", sum(res$rmse_m2 < res$rmse_m3), "sa 50 split\n")

# ---------- Part E: Model diagnostics (m3) ----------

# Ang apat na plot ng diagnostics (linearity, normality, equal variance, influence)
par(mfrow = c(2, 2))
plot(m3)
par(mfrow = c(1, 1))

# Linearity: residuals vs fitted (plot 1 ay nasa itaas)
# Normality ng residuals
print(shapiro.test(residuals(m3)))

# Equal variance: Breusch-Pagan
print(lmtest::bptest(m3))

# Multicollinearity (VIF na nakita na: lahat < 5)
print(vif(m3))

# Influential points: Cook's distance, threshold = 4/n
n_m3 <- nobs(m3)
cooks <- cooks.distance(m3)
cat("Cook's D threshold (4/n):", round(4 / n_m3, 4), "\n")
cat("Bilang ng influential points:", sum(cooks > 4 / n_m3), "\n")
print(which(cooks > 4 / n_m3))

# Influential points: tingnan kung ano sila
tr2[c(4, 28, 30), c("region", "year", "unemployment_rate_pct", "poverty_incidence_families_pct")]

# Refit m3 na wala sila
tr2_clean <- tr2[-c(4, 28, 30), ]
m3_noinf <- lm(unemployment_rate_pct ~ lfpr_pct + pop_15plus_thousands +
                 underemployment_rate_pct + poverty_incidence_families_pct + year_f,
               data = tr2_clean)
print(summary(m3_noinf))