
library(tidyverse)
library(readr)
library(fixest)
library(modelsummary)
library(flextable)
library(officer)
library(kableExtra)

# --------------------------------------------------
# 1. Load final samples
# --------------------------------------------------

analysis_data <- read_csv("analysis_data_resistance_recovery_2018.csv")
main_sample <- read_csv("main_sample_decline_only.csv")
main_recovery_sample <- read_csv("main_recovery_sample_decline_only.csv")

# --------------------------------------------------
# 2. Coefficient labels
# --------------------------------------------------

coef_map_main <- c(
  "log_rd_c" = "Log R&D Intensity",
  "ma_c" = "Managerial Ability",
  "log_rd_c:ma_c" = "Log R&D Intensity × Managerial Ability",
"high_rd_c" = "High Innovation Dummy",
  "high_rd_c:ma_c" = "High Innovation Dummy × Managerial Ability",
  "ma_score_pre" = "Managerial Ability",
  "roa_pre" = "Pre-crisis ROA",
  "size_pre" = "Firm Size",
  "leverage_pre" = "Leverage",
  "liquidity_pre" = "Liquidity",
  "age_pre" = "Firm Age"
)

# --------------------------------------------------
# 4. Main resistance models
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
# 5. Main recovery models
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
# 6. Robustness check 1
# --------------------------------------------------

full_recovery_sample <- analysis_data %>%
  drop_na(recovery_time)

model_resistance_fullsample <- feols(
  resistance ~ log_rd_c * ma_c + roa_pre + size_pre + leverage_pre + liquidity_pre + age_pre | industry,
  data = analysis_data,
  vcov = ~industry
)

model_recovery_fullsample <- feols(
  recovery_time ~ log_rd_c * ma_c + roa_pre + size_pre + leverage_pre + liquidity_pre + age_pre | industry,
  data = full_recovery_sample,
  vcov = ~industry
)

# --------------------------------------------------
# 7. Robustness check 2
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

model_resistance_high <- feols(
  resistance ~ high_rd_c * ma_c + roa_pre + size_pre + leverage_pre + liquidity_pre + age_pre | industry,
  data = main_sample_high,
  vcov = ~industry
)

model_recovery_high <- feols(
  recovery_time ~ high_rd_c * ma_c + roa_pre + size_pre + leverage_pre + liquidity_pre + age_pre | industry,
  data = main_recovery_sample_high,
  vcov = ~industry
)


# --------------------------------------------------
# 9. Descriptive statistics
# --------------------------------------------------

descriptive_table <- main_sample %>%
  select(
    resistance,
    recovery_time,
    log_rd,
    ma_score_pre,
    roa_pre,
    size_pre,
    leverage_pre,
    liquidity_pre,
    age_pre
  ) %>%
  pivot_longer(cols = everything(), names_to = "Variable", values_to = "value") %>%
  mutate(
    Variable = case_match(
      Variable,
      "resistance" ~ "Resistance",
      "recovery_time" ~ "Recovery Time",
      "log_rd" ~ "Log R&D Intensity",
      "ma_score_pre" ~ "Managerial Ability",
      "roa_pre" ~ "Pre-crisis ROA",
      "size_pre" ~ "Firm Size",
      "leverage_pre" ~ "Leverage",
      "liquidity_pre" ~ "Liquidity",
      "age_pre" ~ "Firm Age"
    )
  ) %>%
  group_by(Variable) %>%
  summarise(
    N = sum(!is.na(value)),
    Mean = mean(value, na.rm = TRUE),
    SD = sd(value, na.rm = TRUE),
    Min = min(value, na.rm = TRUE),
    P25 = quantile(value, 0.25, na.rm = TRUE),
    P50 = quantile(value, 0.50, na.rm = TRUE),
    P75 = quantile(value, 0.75, na.rm = TRUE),
    Max = max(value, na.rm = TRUE),
    .groups = "drop"
  )

datasummary_df(
  descriptive_table,
  output = "descriptive_statistics.html",
  fmt = 3
)

# --------------------------------------------------
# 10. Correlation with significance stars
# --------------------------------------------------

correlation_data <- main_sample %>%
  select(
    resistance,
    recovery_time,
    log_rd,
    ma_score_pre,
    roa_pre,
    size_pre,
    leverage_pre,
    liquidity_pre,
    age_pre
  ) %>%
  rename(
    "Resistance" = resistance,
    "Recovery Time" = recovery_time,
    "Log R&D Intensity" = log_rd,
    "Managerial Ability" = ma_score_pre,
    "Pre-crisis ROA" = roa_pre,
    "Firm Size" = size_pre,
    "Leverage" = leverage_pre,
    "Liquidity" = liquidity_pre,
    "Firm Age" = age_pre
  )

cor_pmat <- function(mat) {
  n <- ncol(mat)
  pmat <- matrix(NA, n, n)
  colnames(pmat) <- colnames(mat)
  rownames(pmat) <- colnames(mat)
  
  for (i in 1:n) {
    for (j in 1:n) {
      x <- mat[[i]]
      y <- mat[[j]]
      ok <- complete.cases(x, y)
      pmat[i, j] <- cor.test(x[ok], y[ok])$p.value
    }
  }
  
  pmat
}

cor_mat <- cor(correlation_data, use = "pairwise.complete.obs")
p_mat <- cor_pmat(correlation_data)

stars_fun <- function(p) {
  ifelse(p < 0.01, "***",
         ifelse(p < 0.05, "**",
                ifelse(p < 0.1, "*", "")))
}

cor_star <- matrix("", nrow = nrow(cor_mat), ncol = ncol(cor_mat))
rownames(cor_star) <- rownames(cor_mat)
colnames(cor_star) <- colnames(cor_mat)

for (i in 1:nrow(cor_mat)) {
  for (j in 1:ncol(cor_mat)) {
    cor_star[i, j] <- paste0(sprintf("%.3f", cor_mat[i, j]), stars_fun(p_mat[i, j]))
  }
}

correlation_table <- as.data.frame(cor_star) %>%
  tibble::rownames_to_column("Variable")

datasummary_df(
  correlation_table,
  output = "correlation_with_stars.html"
)

# --------------------------------------------------
# VIF test
# --------------------------------------------------

library(performance)

vif_resistance_base <- check_collinearity(model_resistance_base)
vif_resistance_main <- check_collinearity(model_resistance_main)

vif_recovery_base <- check_collinearity(model_recovery_base)
vif_recovery_main <- check_collinearity(model_recovery_main)

vif_resistance_base
vif_resistance_main
vif_recovery_base
vif_recovery_main

# --------------------------------------------------
# 11. Main models
# --------------------------------------------------

main_models <- list(
  "Resistance Base" = model_resistance_base,
  "Resistance Main" = model_resistance_main,
  "Recovery Base" = model_recovery_base,
  "Recovery Main" = model_recovery_main
)

modelsummary(
  main_models,
  output = "main_models.html",
  coef_map = coef_map_main,
  stars = c("*" = .1, "**" = .05, "***" = .01),
  estimate = "{estimate}{stars}",
  statistic = "({std.error})",
  gof_omit = "AIC|BIC|Log.Lik.|RMSE|Adj.|Within|Pseudo|Std.Errors",
  fmt = 3,
  notes = c("Standard errors in parentheses.", "* p < 0.1, ** p < 0.05, *** p < 0.01")
)

# --------------------------------------------------
# 12. Robustness check 1
# --------------------------------------------------

robustness_full <- list(
  "Resistance Full Sample" = model_resistance_fullsample,
  "Recovery Full Sample" = model_recovery_fullsample
)

modelsummary(
  robustness_full,
  output = "robustness_full.html",
  coef_map = coef_map_main,
  stars = c("*" = .1, "**" = .05, "***" = .01),
  estimate = "{estimate}{stars}",
  statistic = "({std.error})",
  gof_omit = "AIC|BIC|Log.Lik.|RMSE|Adj.|Within|Pseudo|Std.Errors",
  fmt = 3,
  notes = c("Standard errors in parentheses.", "* p < 0.1, ** p < 0.05, *** p < 0.01")
)

# --------------------------------------------------
# 13. Robustness check 2
# --------------------------------------------------

robustness_high <- list(
  "Resistance High Innovation" = model_resistance_high,
  "Recovery High Innovation" = model_recovery_high
)

modelsummary(
  robustness_high,
  output = "robustness_high.html",
  coef_map = coef_map_main,
  stars = c("*" = .1, "**" = .05, "***" = .01),
  estimate = "{estimate}{stars}",
  statistic = "({std.error})",
  gof_omit = "AIC|BIC|Log.Lik.|RMSE|Adj.|Within|Pseudo|Std.Errors",
  fmt = 3,
  notes = c("Standard errors in parentheses.", "* p < 0.1, ** p < 0.05, *** p < 0.01")
)

# --------------------------------------------------
# 15. Characteristics of non-recovering firms
# --------------------------------------------------

# Create recovery group variable
main_sample_recovery <- main_sample %>%
  mutate(
    recovered = if_else(!is.na(recovery_time), "Recovered", "Never Recovered")
  )

# Variables to compare
vars <- c("log_rd", "ma_score_pre", "roa_pre", "size_pre",
          "leverage_pre", "liquidity_pre", "age_pre")

var_labels <- c(
  "log_rd"         = "Log R&D Intensity",
  "ma_score_pre"   = "Managerial Ability",
  "roa_pre"        = "Pre-crisis ROA",
  "size_pre"       = "Firm Size",
  "leverage_pre"   = "Leverage",
  "liquidity_pre"  = "Liquidity",
  "age_pre"        = "Firm Age"
)

# Build comparison table
recovery_table <- map_dfr(vars, function(v) {
  rec   <- main_sample_recovery %>% filter(recovered == "Recovered") %>% pull(!!sym(v))
  never <- main_sample_recovery %>% filter(recovered == "Never Recovered") %>% pull(!!sym(v))

  ttest <- t.test(rec, never)

  tibble(
    Variable            = var_labels[v],
    `Recovered Mean`    = round(mean(rec, na.rm = TRUE), 3),
    `Recovered SD`      = round(sd(rec, na.rm = TRUE), 3),
    `Never Recovered Mean` = round(mean(never, na.rm = TRUE), 3),
    `Never Recovered SD`   = round(sd(never, na.rm = TRUE), 3),
    `p-value`           = round(ttest$p.value, 3)
  )
})

datasummary_df(
  recovery_table,
  output = "recovery_comparison.html",
  fmt = 3
)

