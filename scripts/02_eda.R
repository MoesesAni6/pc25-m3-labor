# Part B: Exploratory data analysis
# Input: data/processed/analysis_data.csv

library(tidyverse)
library(knitr)

d <- read_csv("data/processed/analysis_data.csv", show_col_types = FALSE)

# B1. Descriptive statistics ng lahat ng numeric variable (overall)
desc_overall <- d |>
  select(where(is.numeric), -year, -year_f, -unemp_median_year, -high_unemployment) |>
  pivot_longer(everything(), names_to = "variable", values_to = "value") |>
  group_by(variable) |>
  summarise(n = sum(!is.na(value)),
            mean = mean(value, na.rm = TRUE),
            median = median(value, na.rm = TRUE),
            sd = sd(value, na.rm = TRUE),
            min = min(value, na.rm = TRUE),
            max = max(value, na.rm = TRUE)) |>
  mutate(across(where(is.numeric), ~ round(.x, 2)))

print(desc_overall)

# B2. Descriptive statistics kada taon, para sa unemployment rate ng mga rehiyon
desc_by_year <- d |>
  group_by(year) |>
  summarise(n = sum(!is.na(unemployment_rate_pct)),
            mean_unemp = mean(unemployment_rate_pct, na.rm = TRUE),
            median_unemp = median(unemployment_rate_pct, na.rm = TRUE),
            sd_unemp = sd(unemployment_rate_pct, na.rm = TRUE),
            min_unemp = min(unemployment_rate_pct, na.rm = TRUE),
            max_unemp = max(unemployment_rate_pct, na.rm = TRUE)) |>
  mutate(across(where(is.numeric), ~ round(.x, 2)))

print(desc_by_year)

# B3. Histogram ng unemployment rate (D1)
p1 <- ggplot(d, aes(x = unemployment_rate_pct)) +
  geom_histogram(bins = 15, fill = "steelblue", color = "white") +
  labs(title = "Distribusyon ng Unemployment Rate ng mga Rehiyon, 2014 hanggang 2023",
       x = "Unemployment rate (%)",
       y = "Bilang ng rehiyon-taon",
       caption = "Source: PSA, TABLE 11.1 (Philippine Statistical Yearbook)")

print(p1)

# B4. Boxplot ng unemployment rate kada taon (D1)
p2 <- ggplot(d, aes(x = factor(year), y = unemployment_rate_pct)) +
  geom_boxplot(fill = "lightblue") +
  labs(title = "Unemployment Rate ng mga Rehiyon kada Taon, 2014 hanggang 2023",
       x = "Taon",
       y = "Unemployment rate (%)",
       caption = "Source: PSA, TABLE 11.1 (Philippine Statistical Yearbook)")

print(p2)

# B5. Scatter plot: poverty incidence vs. unemployment rate (D1 + D2, 2018, 2021, 2023)
p3 <- d |>
  filter(!is.na(poverty_incidence_families_pct)) |>
  ggplot(aes(x = poverty_incidence_families_pct, y = unemployment_rate_pct)) +
  geom_point(color = "steelblue", size = 2) +
  geom_smooth(method = "lm", se = TRUE, color = "darkred") +
  labs(title = "Poverty Incidence at Unemployment Rate ng mga Rehiyon, 2018, 2021, 2023",
       x = "Poverty incidence among families (%)",
       y = "Unemployment rate (%)",
       caption = "Source: PSA, Table 1a (poverty) at TABLE 11.1 (labor)")

print(p3)

# B6. Bar chart: average unemployment rate kada rehiyon, 2014 hanggang 2023
p4 <- d |>
  group_by(region) |>
  summarise(avg_unemp = mean(unemployment_rate_pct, na.rm = TRUE)) |>
  ggplot(aes(x = reorder(region, avg_unemp), y = avg_unemp)) +
  geom_col(fill = "steelblue") +
  coord_flip() +
  labs(title = "Average Unemployment Rate kada Rehiyon, 2014 hanggang 2023",
       x = "Rehiyon",
       y = "Average unemployment rate (%)",
       caption = "Source: PSA, TABLE 11.1 (Philippine Statistical Yearbook)")

print(p4)

# B7. Line chart: trend ng unemployment rate, D3 (PSA quarterly) vs. D4 (World Bank, Philippines)
d3_clean <- read_csv("data/processed/d3_clean.csv", show_col_types = FALSE)
d4_ph <- read_csv("data/processed/d4_clean.csv", show_col_types = FALSE) |>
  filter(country == "Philippines")

p5 <- ggplot() +
  geom_line(data = d3_clean, aes(x = period, y = unemployment_rate_pct, color = "PSA (quarterly)"),
            linewidth = 0.7) +
  geom_line(data = d4_ph, aes(x = year, y = unemployment_rate_pct, color = "World Bank (taunan)"),
            linewidth = 0.9) +
  scale_color_manual(values = c("PSA (quarterly)" = "steelblue",
                                "World Bank (taunan)" = "darkred"), name = "Pinagmulan") +
  labs(title = "Trend ng Unemployment Rate ng Pilipinas, 2005 hanggang 2025",
       x = "Taon",
       y = "Unemployment rate (%)",
       caption = "Source: PSA LFS (Rates Key Employment Indicators); World Bank WDI (SL.UEM.TOTL.ZS)")

print(p5)

# B8. Correlation heatmap ng mga numeric variable (D1 + D2)
cor_vars <- d |>
  select(unemployment_rate_pct, employment_rate_pct, lfpr_pct,
         underemployment_rate_pct, pop_15plus_thousands,
         poverty_incidence_families_pct, poverty_threshold_php) |>
  drop_na()

cor_mat <- cor(cor_vars)

cor_long <- as.data.frame(as.table(cor_mat))

p6 <- ggplot(cor_long, aes(x = Var1, y = Var2, fill = Freq)) +
  geom_tile(color = "white") +
  geom_text(aes(label = round(Freq, 2)), size = 3) +
  scale_fill_gradient2(low = "darkred", mid = "white", high = "steelblue",
                       midpoint = 0, limits = c(-1, 1)) +
  labs(title = "Correlation ng mga Numeric Variable",
       x = NULL, y = NULL, fill = "Correlation",
       caption = "Source: PSA, Table 1a at TABLE 11.1") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

print(p6)

# B9. Base R plot: pairs() ng piling variable
pairs(cor_vars[, c("unemployment_rate_pct", "lfpr_pct",
                   "underemployment_rate_pct", "poverty_incidence_families_pct")],
      main = "Scatter plot matrix ng piling variable (PSA, 2014 hanggang 2023)")