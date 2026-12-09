# Part G: ANCOVA
# Input: data/processed/analysis_data.csv
# Y = unemployment_rate_pct, Group = poverty group, Covariate = pop_15plus_thousands

library(tidyverse)
library(car)
library(emmeans)

set.seed(2027)

d <- read_csv("data/processed/analysis_data.csv", show_col_types = FALSE) |>
  mutate(year_f = factor(year_f))

d_pov <- d |>
  filter(!is.na(poverty_incidence_families_pct)) |>
  mutate(poverty_group = factor(if_else(poverty_incidence_families_pct >
                                          median(poverty_incidence_families_pct),
                                        "High poverty", "Low poverty"),
                                levels = c("Low poverty", "High poverty")))

# 1. Tingnan ang raw na mean kada grupo
raw_means <- d_pov |>
  group_by(poverty_group) |>
  summarise(n = n(), raw_mean = mean(unemployment_rate_pct))
print(raw_means)

# 2. Homogeneity of regression slopes: dapat HINDI makabuluhan ang interaction
m_int <- lm(unemployment_rate_pct ~ poverty_group * pop_15plus_thousands, data = d_pov)
print(Anova(m_int, type = 2))

# 3. ANCOVA: kontrolado ang populasyon
m_ancova <- lm(unemployment_rate_pct ~ pop_15plus_thousands + poverty_group, data = d_pov)
print(Anova(m_ancova, type = 2))
print(summary(m_ancova))

# 4. Adjusted (estimated marginal) means
adj_means <- emmeans(m_ancova, "poverty_group")
print(adj_means)
print(pairs(adj_means))