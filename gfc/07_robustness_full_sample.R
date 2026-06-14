
library(tidyverse)
library(readr)
library(fixest)
library(psych)

# --------------------------------------------------
# 1. Load final samples
# --------------------------------------------------

analysis_data <- read_csv("analysis_data_resistance_recovery_2018.csv")
main_sample <- read_csv("main_sample_decline_only.csv")
main_recovery_sample <- read_csv("main_recovery_sample_decline_only.csv")

glimpse(analysis_data)
dim(analysis_data)

glimpse(main_sample)
dim(main_sample)

glimpse(main_recovery_sample)
dim(main_recovery_sample)

# --------------------------------------------------
# 2. Descriptive statistics for final dataset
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
# 4. Correlation matrix for final dataset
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

# --------------------------------------------------
# 6. Main resistance models
# --------------------------------------------------

model_resistance_base <- feols(
  resistance ~ log_rd_c + ma_c + roa_pre + size_pre + leverage_pre + liquidity_pre + age_pre | industry,
  data = main_sample,
  vcov = ~industry
)

summary(model_resistance_base)

model_resistance_main <- feols(
  resistance ~ log_rd_c * ma_c + roa_pre + size_pre + leverage_pre + liquidity_pre + age_pre | industry,
  data = main_sample,
  vcov = ~industry
)

summary(model_resistance_main)

# --------------------------------------------------
# 7. Main recovery models
# --------------------------------------------------

model_recovery_base <- feols(
  recovery_time ~ log_rd_c + ma_c + roa_pre + size_pre + leverage_pre + liquidity_pre + age_pre | industry,
  data = main_recovery_sample,
  vcov = ~industry
)

summary(model_recovery_base)

model_recovery_main <- feols(
  recovery_time ~ log_rd_c * ma_c + roa_pre + size_pre + leverage_pre + liquidity_pre + age_pre | industry,
  data = main_recovery_sample,
  vcov = ~industry
)

summary(model_recovery_main)

# --------------------------------------------------
# 8. Robustness check 1
# full sample
# --------------------------------------------------

full_recovery_sample <- analysis_data %>%
  drop_na(recovery_time) %>%
  mutate(
    log_rd = log(1 + rd_intensity_pre),
    log_rd_c = log_rd - mean(log_rd, na.rm = TRUE),
    ma_c = ma_score_pre - mean(ma_score_pre, na.rm = TRUE)
  )

dim(full_recovery_sample)

model_resistance_fullsample <- feols(
  resistance ~ log_rd_c * ma_c + roa_pre + size_pre + leverage_pre + liquidity_pre + age_pre | industry,
  data = analysis_data,
  vcov = ~industry
)

summary(model_resistance_fullsample)

model_recovery_fullsample <- feols(
  recovery_time ~ log_rd_c * ma_c + roa_pre + size_pre + leverage_pre + liquidity_pre + age_pre | industry,
  data = full_recovery_sample,
  vcov = ~industry
)

summary(model_recovery_fullsample)

# --------------------------------------------------
# 9. Robustness check 2
# high innovation dummy
# --------------------------------------------------

rd_threshold <- quantile(analysis_data$rd_intensity_pre, 0.75, na.rm = TRUE)

analysis_data <- analysis_data %>%
  mutate(
    high_rd = if_else(rd_intensity_pre >= rd_threshold, 1, 0),
    high_rd_c = high_rd - mean(high_rd, na.rm = TRUE)
  )

main_sample_high <- analysis_data %>%
  filter(actual_decline_2008 == 1)

main_recovery_sample_high <- main_sample_high %>%
  drop_na(recovery_time)

dim(main_sample_high)
dim(main_recovery_sample_high)

model_resistance_high <- feols(
  resistance ~ high_rd_c * ma_c + roa_pre + size_pre + leverage_pre + liquidity_pre + age_pre | industry,
  data = main_sample_high,
  vcov = ~industry
)

summary(model_resistance_high)

model_recovery_high <- feols(
  recovery_time ~ high_rd_c * ma_c + roa_pre + size_pre + leverage_pre + liquidity_pre + age_pre | industry,
  data = main_recovery_sample_high,
  vcov = ~industry
)

summary(model_recovery_high)