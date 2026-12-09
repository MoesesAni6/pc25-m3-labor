# Part A: Data cleaning
# Input: data/raw/
# Output: data/processed/analysis_data.csv

library(tidyverse)
library(janitor)

# ---------- D1: TABLE 11.1 (PSA) ----------

# Basahin ang D1: semicolon ang delimiter.
# Nilalaktawan ang 3 linya: title, blangko, at header (pinalitan ng col_names).
d1_raw <- read_delim("data/raw/d1_primary.csv",
                     delim = ";", skip = 3,
                     col_names = c("region", "indicator", as.character(2014:2023)),
                     show_col_types = FALSE)

glimpse(d1_raw)

# Linisin ang region at i-convert sa long format (850 rows)
d1_long <- d1_raw |>
  mutate(region = str_remove(region, "^\\.\\."),
         indicator = case_match(indicator,
                                "Philippines (in thousands)"     ~ "pop_15plus_thousands",
                                "Labor Force Participation Rate" ~ "lfpr_pct",
                                "Employment Rate"                ~ "employment_rate_pct",
                                "Unemployment Rate"              ~ "unemployment_rate_pct",
                                "Underemployment Rate"           ~ "underemployment_rate_pct")) |>
  pivot_longer(cols = -c(region, indicator),
               names_to = "year", values_to = "value") |>
  mutate(year = as.integer(year))

print(nrow(d1_long))   # dapat 850

# I-reshape pabalik sa isang row bawat rehiyon-taon (170 rows, 7 columns)
d1_wide <- d1_long |>
  pivot_wider(names_from = indicator, values_from = value)

glimpse(d1_wide)

# Binary outcome: mas mataas ba sa median ng lahat ng rehiyon ang unemployment sa taong iyon?
d1 <- d1_wide |>
  group_by(year) |>
  mutate(unemp_median_year = median(unemployment_rate_pct, na.rm = TRUE),
         high_unemployment = as.integer(unemployment_rate_pct > unemp_median_year)) |>
  ungroup() |>
  mutate(region = factor(region),
         year_f = factor(year),
         high_unemployment_f = factor(high_unemployment,
                                      levels = c(0, 1),
                                      labels = c("Below median", "Above median")))

print(nrow(d1))
print(table(d1$high_unemployment_f))

write_csv(d1, "data/processed/d1_clean.csv")

# ---------- D2: Table 1a (PSA), poverty incidence among families ----------

# Basahin ang D2: semicolon ang delimiter, 3 linya ang nilalaktawan.
d2_raw <- read_delim("data/raw/d2_supplementary.csv",
                     delim = ";", skip = 3,
                     col_names = c("geo",
                                   "thr_2018", "thr_2021", "thr_2023",
                                   "inc_2018", "inc_2021", "inc_2023"),
                     show_col_types = FALSE)

# Linisin ang pangalan ng rehiyon (alisin ang ".." at footnote markers), at i-reshape sa long format
d2_long <- d2_raw |>
  mutate(region = geo |>
           str_remove("^\\.\\.") |>
           str_remove("\\s+[r0-9a-c*,/ ]+$") |>
           str_squish()) |>
  select(-geo) |>
  pivot_longer(-region, names_to = c(".value", "year"),
               names_pattern = "(thr|inc)_(\\d{4})") |>
  mutate(year = as.integer(year)) |>
  rename(poverty_threshold_php = thr,
         poverty_incidence_families_pct = inc)

glimpse(d2_long)

# Ihambing ang mga pangalan ng rehiyon sa D1 at D2
print(sort(unique(d1$region)))
print(sort(unique(d2_long$region)))

# ---------- Mapping ng pangalan ng rehiyon (D2 -> D1) ----------

d2_long <- d2_long |>
  mutate(region = case_match(region,
                             "Bangsamoro Autonomous Region in Muslim Mindanao (BARMM)" ~ "BARMM",
                             "Cordillera Administrative Region (CAR)"                  ~ "CAR",
                             "MIMAROPA Region"                                         ~ "MIMAROPA",
                             "National Capital Region (NCR)"                           ~ "NCR",
                             "Negros Island Region (NIR)"                              ~ "NIR",
                             "Region I (Ilocos Region)"                                ~ "Ilocos Region",
                             "Region II (Cagayan Valley)"                              ~ "Cagayan Valley",
                             "Region III (Central Luzon)"                              ~ "Central Luzon",
                             "Region IV-A (CALABARZON)"                                ~ "CALABARZON",
                             "Region V (Bicol Region)"                                 ~ "Bicol Region",
                             "Region VI (Western Visayas)"                             ~ "Western Visayas",
                             "Region VII (Central Visayas)"                            ~ "Central Visayas",
                             "Region VIII (Eastern Visayas)"                           ~ "Eastern Visayas",
                             "Region IX (Zamboanga Peninsula)"                         ~ "Zamboanga Peninsula",
                             "Region X (Northern Mindanao)"                            ~ "Northern Mindanao",
                             "Region XI (Davao Region)"                                ~ "Davao Region",
                             "Region XII (SOCCSKSARGEN)"                               ~ "SOCCSKSARGEN",
                             "Region XIII (Caraga)"                                    ~ "Caraga"))

# ---------- Join D1 at D2 ----------

d1 <- d1 |> mutate(region = as.character(region))

# Ilista ang rehiyon ng D2 na walang katapat sa D1 (dapat NIR lang)
anti_join(d2_long, d1, by = c("region", "year")) |> distinct(region) |> print()

d_analysis <- d1 |>
  left_join(d2_long, by = c("region", "year"))

print(nrow(d1))          # dapat 170
print(nrow(d_analysis))  # dapat 170 pa rin (walang multiplication)
print(sum(!is.na(d_analysis$poverty_incidence_families_pct)))  # dapat 51

# ---------- D3: Unemployment rate, national (PSA LFS) ----------

# Basahin ang D3: semicolon ang delimiter, 3 linya ang nilalaktawan.
# Ang "." sa file ay walang datos, kaya ginawang NA.
d3_raw <- read_delim("data/raw/d3_timeseries.csv",
                     delim = ";", skip = 3,
                     col_names = c("year", "month", "unemployment_rate_pct"),
                     na = ".", show_col_types = FALSE)

glimpse(d3_raw)

# Itira lang ang Enero, Abril, Hulyo, at Oktubre (quarterly), at alisin ang walang datos
d3_q <- d3_raw |>
  filter(month %in% c("January", "April", "July", "October")) |>
  drop_na(unemployment_rate_pct) |>
  mutate(quarter = match(month, c("January", "April", "July", "October")),
         period = year + (quarter - 1) / 4)

print(nrow(d3_q))        # dapat 87
print(range(d3_q$year))  # dapat 2005 at 2026
print(head(d3_q, 3))

write_csv(d3_q, "data/processed/d3_clean.csv")

# ---------- D4: Unemployment rate, ILO modeled estimate (World Bank) ----------

# Basahin ang D4: 4 na linya ng metadata ang nilalaktawan, header ay nasa linya 5.
d4_raw <- read_delim("data/raw/d4_validation.csv",
                     delim = ",", skip = 4,
                     show_col_types = FALSE)

# Piliin ang Philippines at ASEAN na kapitbahay, i-reshape mula wide tungo sa long
d4_long <- d4_raw |>
  filter(`Country Name` %in% c("Philippines", "Indonesia", "Malaysia",
                               "Thailand", "Viet Nam")) |>
  pivot_longer(cols = matches("^\\d{4}$"),
               names_to = "year", values_to = "unemployment_rate_pct") |>
  mutate(year = as.integer(year),
         unemployment_rate_pct = as.numeric(unemployment_rate_pct)) |>
  filter(year >= 2005, !is.na(unemployment_rate_pct)) |>
  select(country = `Country Name`, year, unemployment_rate_pct)

print(nrow(d4_long))           # dapat 105
print(table(d4_long$country))  # dapat 21 bawat bansa
print(range(d4_long$year))     # dapat 2005 at 2025

write_csv(d4_long, "data/processed/d4_clean.csv")

# ---------- Part A (karagdagan): missing values, duplicates, outliers, cleaning log ----------

# A1. Missing values kada variable
na_counts <- colSums(is.na(d_analysis))
print(na_counts)

# Desisyon sa NA: ang poverty variable ay walang datos sa 2014-2017, 2019, 2020, 2022.
# Hindi ito i-impute, dahil walang publikasyon sa mga taong iyon.
# Iiwan bilang NA, at ang analysis sa D2 ay gagawin lang sa 2018, 2021, 2023.

# A2. Duplicates: alisin kung may magkaparehong region at year
n_before_dup <- nrow(d_analysis)
d_clean <- d_analysis |> distinct(region, year, .keep_all = TRUE)
n_dup_removed <- n_before_dup - nrow(d_clean)
print(paste("Duplicates na natanggal:", n_dup_removed))

# A3. Outliers gamit ang IQR rule
iqr_flag <- function(x) {
  q <- quantile(x, c(0.25, 0.75), na.rm = TRUE)
  iqr <- q[2] - q[1]
  x < q[1] - 1.5 * iqr | x > q[2] + 1.5 * iqr
}

out_vars <- c("unemployment_rate_pct", "lfpr_pct", "underemployment_rate_pct",
              "pop_15plus_thousands", "poverty_incidence_families_pct")

outlier_summary <- map_dfr(out_vars, function(v) {
  flag <- iqr_flag(d_clean[[v]])
  tibble(variable = v,
         n_outliers = sum(flag, na.rm = TRUE),
         lower_fence = round(quantile(d_clean[[v]], 0.25, na.rm = TRUE) -
                               1.5 * IQR(d_clean[[v]], na.rm = TRUE), 2),
         upper_fence = round(quantile(d_clean[[v]], 0.75, na.rm = TRUE) +
                               1.5 * IQR(d_clean[[v]], na.rm = TRUE), 2))
})
print(outlier_summary)

# Desisyon sa outliers: KEEP lahat. Totoong datos ang mga ito (halimbawa ang 2020 pandemya
# at ang mataas na unemployment sa ilang rehiyon), kaya hindi tama itong alisin o i-cap.

# A4. Cleaning log
cleaning_log <- tibble(
  step = c("Import D1 (wide, 85 rows)",
           "Pivot D1 to long (indicator x year)",
           "Pivot D1 back to region-year",
           "Add binary outcome (D1)",
           "Import D2 (wide)",
           "Pivot D2 to long (threshold, incidence x year)",
           "Harmonize region names (D2 to D1)",
           "Left join D1 + D2",
           "Remove duplicates (region + year)"),
  rows_before = c(NA, nrow(d1_raw), nrow(d1_long), nrow(d1_wide), NA,
                  nrow(d2_raw), nrow(d2_long), nrow(d1), n_before_dup),
  rows_after  = c(nrow(d1_raw), nrow(d1_long), nrow(d1_wide), nrow(d1),
                  nrow(d2_raw), nrow(d2_long), nrow(d2_long), nrow(d_analysis), nrow(d_clean)),
  reason = c("Raw file na ini-import tulad ng PSA",
             "Ang bawat indicator at taon ay naging row (5 indicator x 10 taon x 17 rehiyon)",
             "Isang row bawat rehiyon-taon para sa analysis",
             "Mas mataas sa median ng taon ang unemployment",
             "Raw file na ini-import tulad ng PSA",
             "Ang bawat taon ay naging row (2 variable x 3 taon x 18 rehiyon)",
             "Magkaiba ang pangalan ng rehiyon sa D1 at D2",
             "Left join sa region at year; ang NIR ay walang katapat sa D1 at hindi isinama",
             "Walang nadoble, kaya walang natanggal")
)
print(cleaning_log)
write_csv(cleaning_log, "data/processed/cleaning_log.csv")

# I-save ang final analysis table (malinis, walang duplicate)
write_csv(d_clean, "data/processed/analysis_data.csv")