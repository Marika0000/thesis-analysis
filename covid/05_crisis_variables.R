
library(tidyverse)
library(readr)
library(fixest)
library(modelsummary)
library(flextable)
library(officer)
library(kableExtra)

# --------------------------------------------------
# 1. Load final dataset
# --------------------------------------------------

data_final <- read_csv("compustat_with_ma_score.csv")

# --------------------------------------------------
# 2. Define crisis periods for COVID
# pre-crisis = 2017-2019
# shock = 2020
# recovery = 2021-2024
# --------------------------------------------------

data_final <- data_final %>%
  mutate(
    period = case_when(
      fyear >= 2017 & fyear <= 2019 ~ "pre_crisis",
      fyear == 2020 ~ "shock",
      fyear >= 2021 & fyear <= 2024 ~ "recovery",
      TRUE ~ NA_character_
    )
  )

table(data_final$period, useNA = "ifany")

# --------------------------------------------------
# 3. Keep only years used for COVID analysis
# --------------------------------------------------

crisis_data <- data_final %>%
  filter(fyear >= 2017 & fyear <= 2024)

dim(crisis_data)

# --------------------------------------------------
# 4. Construct pre-crisis firm averages (2017-2019)
# --------------------------------------------------

pre_crisis_firm <- crisis_data %>%
  filter(period == "pre_crisis") %>%
  group_by(gvkey) %>%
  summarise(
    roa_pre = mean(roa, na.rm = TRUE),
    rd_intensity_pre = mean(rd_intensity, na.rm = TRUE),
    ma_score_pre = mean(ma_score, na.rm = TRUE),
    size_pre = mean(size, na.rm = TRUE),
    leverage_pre = mean(leverage, na.rm = TRUE),
    liquidity_pre = mean(liquidity, na.rm = TRUE),
    age_pre = mean(age, na.rm = TRUE),
    industry = last(industry),
    .groups = "drop"
  )

dim(pre_crisis_firm)

# --------------------------------------------------
# 7. Shock year ROA (2020)
# --------------------------------------------------

shock_firm <- crisis_data %>%
  filter(period == "shock") %>%
  select(gvkey, roa_shock = roa)

dim(shock_firm)

# --------------------------------------------------
# 8. Calculate resistance + decline flag
# --------------------------------------------------

resistance_data <- pre_crisis_firm %>%
  left_join(shock_firm, by = "gvkey") %>%
  mutate(
    resistance = roa_shock - roa_pre,
    actual_decline_2020 = if_else(!is.na(roa_shock) & roa_shock < roa_pre, 1, 0)
  )

summary(resistance_data$resistance)
table(resistance_data$actual_decline_2020, useNA = "ifany")

# --------------------------------------------------
# 9. Calculate recovery time
# --------------------------------------------------

recovery_data <- crisis_data %>%
  filter(period == "recovery") %>%
  select(gvkey, fyear, roa) %>%
  left_join(
    pre_crisis_firm %>% select(gvkey, roa_pre),
    by = "gvkey"
  ) %>%
  mutate(
    recovered = roa >= roa_pre & !is.na(roa_pre)
  ) %>%
  group_by(gvkey) %>%
  summarise(
    recovery_year = ifelse(
      any(recovered, na.rm = TRUE),
      min(fyear[recovered], na.rm = TRUE),
      NA_real_
    ),
    .groups = "drop"
  ) %>%
  mutate(
    recovery_time = recovery_year - 2020
  )

summary(recovery_data$recovery_time)

# --------------------------------------------------
# 10. Create final firm-level analysis dataset
# --------------------------------------------------

analysis_data <- resistance_data %>%
  left_join(
    recovery_data %>% select(gvkey, recovery_year, recovery_time),
    by = "gvkey"
  ) %>%
  select(
    gvkey, industry, roa_pre, roa_shock, resistance,
    actual_decline_2020, recovery_year, recovery_time,
    rd_intensity_pre, ma_score_pre, size_pre,
    leverage_pre, liquidity_pre, age_pre
  ) %>%
  drop_na(
    roa_pre, resistance, rd_intensity_pre, ma_score_pre,
    size_pre, leverage_pre, liquidity_pre, age_pre
  )

dim(analysis_data)

# --------------------------------------------------
# 11. Winsorize variables on final analysis sample
# --------------------------------------------------

winsorize <- function(x, p = 0.01) {
  qnt <- quantile(x, probs = c(p, 1 - p), na.rm = TRUE)
  x[x < qnt[1]] <- qnt[1]
  x[x > qnt[2]] <- qnt[2]
  return(x)
}

analysis_data <- analysis_data %>%
  mutate(
    resistance       = winsorize(resistance),
    roa_pre          = winsorize(roa_pre),
    rd_intensity_pre = winsorize(rd_intensity_pre),
    ma_score_pre     = winsorize(ma_score_pre),
    size_pre         = winsorize(size_pre),
    leverage_pre     = winsorize(leverage_pre),
    liquidity_pre    = winsorize(liquidity_pre),
    age_pre          = winsorize(age_pre)
  )

# --------------------------------------------------
# 12. Create transformed variables
# --------------------------------------------------

analysis_data <- analysis_data %>%
  mutate(
    log_rd = log(1 + rd_intensity_pre),
    log_rd_c = log_rd - mean(log_rd, na.rm = TRUE),
    ma_c = ma_score_pre - mean(ma_score_pre, na.rm = TRUE)
  )

# --------------------------------------------------
# 13. Restrict to firms that declined in 2020
# consistent with GFC main analysis
# --------------------------------------------------

main_sample <- analysis_data %>%
  filter(actual_decline_2020 == 1)

main_recovery_sample <- main_sample %>%
  drop_na(recovery_time)

dim(main_sample)
dim(main_recovery_sample)

# --------------------------------------------------
# 13. Recovery rate check
# --------------------------------------------------

n_total <- nrow(main_sample)
n_recovered <- nrow(main_recovery_sample)
n_not_recovered <- n_total - n_recovered

cat("Total firms in main sample:", n_total, "\n")
cat("Firms that recovered:", n_recovered, "\n")
cat("Firms that did not recover within 2021-2024:", n_not_recovered, "\n")
cat("Recovery rate:", round(n_recovered / n_total * 100, 1), "%\n")

# --------------------------------------------------
# 14. Coefficient labels
# consistent with GFC code
# --------------------------------------------------

coef_map_main <- c(
  "log_rd_c" = "Log R&D Intensity",
  "ma_c" = "Managerial Ability",
  "log_rd_c:ma_c" = "Log R&D Intensity × Managerial Ability",
  "ma_score_pre" = "Managerial Ability",
  "roa_pre" = "Pre-crisis ROA",
  "size_pre" = "Firm Size",
  "leverage_pre" = "Leverage",
  "liquidity_pre" = "Liquidity",
  "age_pre" = "Firm Age"
)

# --------------------------------------------------
# 15. Resistance models
# --------------------------------------------------

model_resistance_base <- feols(
  resistance ~ log_rd_c + ma_c + roa_pre + size_pre + leverage_pre + liquidity_pre + age_pre | industry,
  data = main_sample,
  vcov = ~industry
)

model_resistance_main <- feols(
  resistance ~ log_rd_c * ma_c + roa_pre + size_pre + leverage_pre + liquidity_pre + age_pre | industry,
  data = main_sample,
  vcov = ~industry
)

# --------------------------------------------------
# 17. Recovery models
# --------------------------------------------------

model_recovery_base <- feols(
  recovery_time ~ log_rd_c + ma_c + roa_pre + size_pre + leverage_pre + liquidity_pre + age_pre | industry,
  data = main_recovery_sample,
  vcov = ~industry
)

model_recovery_main <- feols(
  recovery_time ~ log_rd_c * ma_c + roa_pre + size_pre + leverage_pre + liquidity_pre + age_pre | industry,
  data = main_recovery_sample,
  vcov = ~industry
)

# --------------------------------------------------
# 18. Table: main models COVID (Table A4)
# --------------------------------------------------

main_models <- list(
  "Resistance Base" = model_resistance_base,
  "Resistance Main" = model_resistance_main,
  "Recovery Base" = model_recovery_base,
  "Recovery Main" = model_recovery_main
)

modelsummary(
  main_models,
  output = "robustness_covid.html",
  coef_map = coef_map_main,
  stars = c("*" = .1, "**" = .05, "***" = .01),
  estimate = "{estimate}{stars}",
  statistic = "({std.error})",
  gof_omit = "AIC|BIC|Log.Lik.|RMSE|Adj.|Within|Pseudo|Std.Errors",
  fmt = 3,
  notes = c("Standard errors in parentheses.", "* p < 0.1, ** p < 0.05, *** p < 0.01")
)

# --------------------------------------------------
# 19. Save final datasets
# --------------------------------------------------

write_csv(analysis_data, "analysis_data_covid.csv")
write_csv(main_sample, "main_sample_covid_decline_only.csv")
write_csv(main_recovery_sample, "main_recovery_sample_covid_decline_only.csv")