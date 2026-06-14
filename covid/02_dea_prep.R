#rm(list = ls())

library(tidyverse)
library(readr)

compustat <- read_csv("compustat_cleaned.csv")

names(compustat)
dim(compustat)
glimpse(compustat)

# --------------------------------------------------
# 1. Prepare dataset for DEA (managerial ability stage 1)
# --------------------------------------------------

dea_data <- compustat %>%
  select(gvkey, fyear, sic, sale, cogs, xsga, ppent, intan, age, size)

glimpse(dea_data)
dim(dea_data)

# --------------------------------------------------
# 2. Check missing values in DEA variables
# --------------------------------------------------

sum(is.na(dea_data$sic))
sum(is.na(dea_data$sale))
sum(is.na(dea_data$cogs))
sum(is.na(dea_data$xsga))
sum(is.na(dea_data$ppent))
sum(is.na(dea_data$intan))

# --------------------------------------------------
# 3. Remove observations with missing DEA variables
# --------------------------------------------------

dea_data <- dea_data %>%
  drop_na(sic, sale, cogs, xsga, ppent, intan)

dim(dea_data)
n_distinct(dea_data$gvkey)

# --------------------------------------------------
# 4. Create industry variable (2-digit SIC)
# --------------------------------------------------

dea_data <- dea_data %>%
  mutate(industry = floor(sic / 100))

table(dea_data$industry)

# --------------------------------------------------
# 5. Optional: exclude financials and utilities
# --------------------------------------------------

dea_data <- dea_data %>%
  filter(!(sic >= 4900 & sic <= 4999)) %>%
  filter(!(sic >= 6000 & sic <= 6999))

dim(dea_data)

# --------------------------------------------------
# 6. Check number of observations in each industry
# --------------------------------------------------

industry_counts <- dea_data %>%
  group_by(industry) %>%
  summarise(n_obs = n(), .groups = "drop")

summary(industry_counts$n_obs)

industry_counts %>%
  filter(n_obs < 100) %>%
  arrange(n_obs, industry)

# --------------------------------------------------
# 7. Remove industries with fewer than 100 observations
# --------------------------------------------------

dea_data <- dea_data %>%
  group_by(industry) %>%
  filter(n() >= 100) %>%
  ungroup()

dim(dea_data)
n_distinct(dea_data$gvkey)

# --------------------------------------------------
# 8. Check zeros and negative values in DEA variables
# --------------------------------------------------

dea_data %>%
  summarise(
    sale_le_0  = sum(sale <= 0, na.rm = TRUE),
    cogs_lt_0  = sum(cogs < 0, na.rm = TRUE),
    xsga_lt_0  = sum(xsga < 0, na.rm = TRUE),
    ppent_lt_0 = sum(ppent < 0, na.rm = TRUE),
    intan_lt_0 = sum(intan < 0, na.rm = TRUE),
    cogs_eq_0  = sum(cogs == 0, na.rm = TRUE),
    xsga_eq_0  = sum(xsga == 0, na.rm = TRUE),
    ppent_eq_0 = sum(ppent == 0, na.rm = TRUE),
    intan_eq_0 = sum(intan == 0, na.rm = TRUE)
  )

# --------------------------------------------------
# 9. Remove problematic observations before DEA
# --------------------------------------------------

dea_data <- dea_data %>%
  filter(
    sale > 0,
    cogs >= 0,
    xsga >= 0,
    ppent >= 0,
    intan >= 0
  )

dim(dea_data)

# --------------------------------------------------
# 10. Replace zero inputs with a very small value
# --------------------------------------------------

dea_data <- dea_data %>%
  mutate(
    cogs  = ifelse(cogs == 0, 0.0001, cogs),
    xsga  = ifelse(xsga == 0, 0.0001, xsga),
    ppent = ifelse(ppent == 0, 0.0001, ppent),
    intan = ifelse(intan == 0, 0.0001, intan)
  )

dea_data %>%
  summarise(
    cogs_eq_0  = sum(cogs == 0, na.rm = TRUE),
    xsga_eq_0  = sum(xsga == 0, na.rm = TRUE),
    ppent_eq_0 = sum(ppent == 0, na.rm = TRUE),
    intan_eq_0 = sum(intan == 0, na.rm = TRUE)
  )

# --------------------------------------------------
# 11. Winsorize DEA variables (1% and 99%)
# --------------------------------------------------

winsor <- function(x) {
  qnt <- quantile(x, probs = c(0.01, 0.99), na.rm = TRUE)
  x[x < qnt[1]] <- qnt[1]
  x[x > qnt[2]] <- qnt[2]
  return(x)
}

dea_data <- dea_data %>%
  mutate(
    sale  = winsor(sale),
    cogs  = winsor(cogs),
    xsga  = winsor(xsga),
    ppent = winsor(ppent),
    intan = winsor(intan)
  )

# --------------------------------------------------
# 12. Final checks before DEA
# --------------------------------------------------

dim(dea_data)
n_distinct(dea_data$gvkey)

summary(dea_data$sale)
summary(dea_data$cogs)
summary(dea_data$xsga)
summary(dea_data$ppent)
summary(dea_data$intan)

write_csv(dea_data, "dea_data_ready_for_python.csv")


