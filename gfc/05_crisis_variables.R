
# --------------------------------------------------
# 1. Load libraries
# --------------------------------------------------

library(tidyverse)
library(readr)
library(fixest)
library(psych)

# --------------------------------------------------
# 2. Load main dataset
# --------------------------------------------------

data_final <- read_csv("compustat_with_ma_score.csv")

glimpse(data_final)
dim(data_final)

# --------------------------------------------------
# 3. Load extended ROA dataset
# --------------------------------------------------

roa_extended <- read_csv("roa.csv")

glimpse(roa_extended)
dim(roa_extended)

# --------------------------------------------------
# 4. Define crisis periods
# pre-crisis = 2005-2007
# shock = 2008
# --------------------------------------------------

data_final <- data_final %>%
  mutate(
    period = case_when(
      fyear >= 2005 & fyear <= 2007 ~ "pre_crisis",
      fyear == 2008 ~ "shock",
      TRUE ~ NA_character_
    )
  )

table(data_final$period, useNA = "ifany")

# --------------------------------------------------
# 5. Keep only years needed from main dataset
# --------------------------------------------------

crisis_data <- data_final %>%
  filter(fyear >= 2005 & fyear <= 2008)

dim(crisis_data)

# --------------------------------------------------
# 6. Descriptive statistics for crisis sample
# --------------------------------------------------

describe(
  crisis_data %>%
    select(roa, rd_intensity, ma_score, size, leverage, liquidity, age)
)

# --------------------------------------------------
# 7. Correlation matrix for crisis sample
# --------------------------------------------------

cor_matrix <- crisis_data %>%
  select(roa, rd_intensity, ma_score, size, leverage, liquidity, age) %>%
  cor(use = "pairwise.complete.obs")

print(cor_matrix)

# --------------------------------------------------
# 8. Construct pre-crisis firm averages
# 2005-2007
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
# 9. Shock year ROA
# 2008
# --------------------------------------------------

shock_firm <- crisis_data %>%
  filter(period == "shock") %>%
  select(gvkey, roa_shock = roa)

dim(shock_firm)

# --------------------------------------------------
# 10. Calculate resistance
# resistance = shock ROA - pre-crisis ROA
# less negative value = better resistance
# --------------------------------------------------

resistance_data <- pre_crisis_firm %>%
  left_join(shock_firm, by = "gvkey") %>%
  mutate(
    resistance = roa_shock - roa_pre,
    actual_decline_2008 = if_else(!is.na(roa_shock) & roa_shock < roa_pre, 1, 0)
  )

summary(resistance_data$resistance)
table(resistance_data$actual_decline_2008, useNA = "ifany")

# --------------------------------------------------
# 11. Prepare ROA panel for recovery calculation
# Main recovery window: 2009-2018
# ROA = ni / at
# --------------------------------------------------

recovery_panel <- roa_extended %>%
  mutate(
    roa = if_else(!is.na(at) & at > 0, ni / at, NA_real_)
  ) %>%
  filter(fyear >= 2009 & fyear <= 2018) %>%
  select(gvkey, fyear, roa) %>%
  distinct(gvkey, fyear, .keep_all = TRUE)

dim(recovery_panel)
summary(recovery_panel$roa)

# --------------------------------------------------
# 12. Calculate recovery year and recovery time
# Recovery means returning to pre-crisis average ROA
# --------------------------------------------------

recovery_data <- recovery_panel %>%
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
    recovery_time = recovery_year - 2008
  )

summary(recovery_data$recovery_time)
table(recovery_data$recovery_time, useNA = "ifany")

# --------------------------------------------------
# 13. Create final firm-level analysis dataset
# --------------------------------------------------

analysis_data <- resistance_data %>%
  left_join(
    recovery_data %>% select(gvkey, recovery_year, recovery_time),
    by = "gvkey"
  ) %>%
  select(
    gvkey,
    industry,
    roa_pre,
    roa_shock,
    resistance,
    actual_decline_2008,
    recovery_year,
    recovery_time,
    rd_intensity_pre,
    ma_score_pre,
    size_pre,
    leverage_pre,
    liquidity_pre,
    age_pre
  ) %>%
  drop_na(
    roa_pre,
    resistance,
    rd_intensity_pre,
    ma_score_pre,
    size_pre,
    leverage_pre,
    liquidity_pre,
    age_pre
  )

dim(analysis_data)
summary(analysis_data$resistance)

# --------------------------------------------------
# 14. Winsorize variables on final analysis sample
# --------------------------------------------------

winsorize <- function(x, p = 0.01) {
  qnt <- quantile(x, probs = c(p, 1 - p), na.rm = TRUE)
  x[x < qnt[1]] <- qnt[1]
  x[x > qnt[2]] <- qnt[2]
  return(x)
}

analysis_data <- analysis_data %>%
  mutate(
    resistance     = winsorize(resistance),
    roa_pre        = winsorize(roa_pre),
    rd_intensity_pre = winsorize(rd_intensity_pre),
    ma_score_pre   = winsorize(ma_score_pre),
    size_pre       = winsorize(size_pre),
    leverage_pre   = winsorize(leverage_pre),
    liquidity_pre  = winsorize(liquidity_pre),
    age_pre        = winsorize(age_pre)
  )

# --------------------------------------------------
# 15. Create transformed variables
# --------------------------------------------------

analysis_data <- analysis_data %>%
  mutate(
    log_rd = log(1 + rd_intensity_pre),
    log_rd_c = log_rd - mean(log_rd, na.rm = TRUE),
    ma_c = ma_score_pre - mean(ma_score_pre, na.rm = TRUE)
  )

# --------------------------------------------------
# 16. Descriptive statistics for final dataset
# --------------------------------------------------

describe(
  analysis_data %>%
    select(
      resistance,
      recovery_time,
      rd_intensity_pre,
      log_rd,
      ma_score_pre,
      size_pre,
      leverage_pre,
      liquidity_pre,
      age_pre
    )
)

# --------------------------------------------------
# 17. Correlation matrix for final dataset
# --------------------------------------------------

cor_matrix_final <- analysis_data %>%
  select(
    resistance,
    recovery_time,
    log_rd,
    ma_score_pre,
    size_pre,
    leverage_pre,
    liquidity_pre,
    age_pre
  ) %>%
  cor(use = "pairwise.complete.obs")

print(cor_matrix_final)

# ==================================================
# MAIN MODELS
# Only firms that actually declined in 2008
# ==================================================

main_sample <- analysis_data %>%
  filter(actual_decline_2008 == 1)

dim(main_sample)

# --------------------------------------------------
# 18. Main sample
# --------------------------------------------------

# --------------------------------------------------
# 19. Main recovery sample

# Only firms that actually declined in 2008 and recovered within the window
# --------------------------------------------------

main_recovery_sample <- main_sample %>%
  drop_na(recovery_time)

dim(main_recovery_sample)

# --------------------------------------------------
# 20. Save final datasets
# --------------------------------------------------

write_csv(crisis_data, "crisis_data_main_gfc.csv")
write_csv(recovery_panel, "recovery_panel_roa_2009_2018.csv")
write_csv(recovery_data, "recovery_data_2018.csv")
write_csv(analysis_data, "analysis_data_resistance_recovery_2018.csv")
write_csv(main_sample, "main_sample_decline_only.csv")
write_csv(main_recovery_sample, "main_recovery_sample_decline_only.csv")

