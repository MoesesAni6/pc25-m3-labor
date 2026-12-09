# Part C: Hypothesis testing (alpha = 0.05)
# Input: data/processed/analysis_data.csv
# Output: resulta ng tatlong test

library(tidyverse)
library(car)
library(effectsize)

set.seed(2027)

d <- read_csv("data/processed/analysis_data.csv", show_col_types = FALSE) |>
  mutate(year_f = factor(year_f))

# =====================================================================
# TEST 1: Dalawang grupo (Welch t-test)
# H0: Pareho ang average unemployment ng mataas at mababang poverty na rehiyon.
# H1: Magkaiba ang average unemployment ng dalawang grupo.
# =====================================================================

d_pov <- d |>
  filter(!is.na(poverty_incidence_families_pct)) |>
  mutate(poverty_group = if_else(poverty_incidence_families_pct >
                                   median(poverty_incidence_families_pct),
                                 "High poverty", "Low poverty"))

print(table(d_pov$poverty_group))

d_pov |>
  group_by(poverty_group) |>
  summarise(n = n(), shapiro_p = shapiro.test(unemployment_rate_pct)$p.value)

t_res <- t.test(unemployment_rate_pct ~ poverty_group, data = d_pov, var.equal = FALSE)
print(t_res)

print(cohens_d(unemployment_rate_pct ~ poverty_group, data = d_pov))

# =====================================================================
# TEST 2: Tatlo o higit pang grupo (ANOVA)
# H0: Pareho ang average unemployment sa lahat ng taon.
# H1: Hindi bababa sa isang taon ang may ibang average.
# =====================================================================

aov_res <- aov(unemployment_rate_pct ~ year_f, data = d)
print(summary(aov_res))

print(shapiro.test(residuals(aov_res)))
print(leveneTest(unemployment_rate_pct ~ year_f, data = d))

print(eta_squared(aov_res))

kw_res <- kruskal.test(unemployment_rate_pct ~ year_f, data = d)
print(kw_res)

# =====================================================================
# TEST 3: Ugnayan ng dalawang variable (correlation)
# H0: Walang ugnayan ang unemployment at poverty incidence. rho = 0
# H1: May ugnayan ang dalawa. rho != 0
# =====================================================================

print(shapiro.test(d_pov$unemployment_rate_pct))
print(shapiro.test(d_pov$poverty_incidence_families_pct))

cor_pearson <- cor.test(d_pov$unemployment_rate_pct,
                        d_pov$poverty_incidence_families_pct,
                        method = "pearson")
print(cor_pearson)

cor_spearman <- cor.test(d_pov$unemployment_rate_pct,
                         d_pov$poverty_incidence_families_pct,
                         method = "spearman", exact = FALSE)
print(cor_spearman)