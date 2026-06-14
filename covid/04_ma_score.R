library(tidyverse)
library(readr)
library(AER)

compustat <- read_csv("compustat_cleaned.csv")
dea_results <- read_csv("dea_stage1_results.csv")

glimpse(compustat)
glimpse(dea_results)

# --------------------------------------------------
# 1. Ensure gvkey has the same format in both datasets
# --------------------------------------------------

# convert gvkey in Compustat to character
compustat <- compustat %>%
  mutate(gvkey = as.character(gvkey))

# convert gvkey in DEA results to 6-digit character with leading zeros
dea_results <- dea_results %>%
  mutate(gvkey = sprintf("%06d", as.integer(gvkey)))

# check that the format is now consistent
head(compustat$gvkey)
head(dea_results$gvkey)

# --------------------------------------------------
# 2. Merge DEA efficiency scores with Compustat data
# --------------------------------------------------

ma_data <- compustat %>%
  left_join(
    dea_results %>% select(gvkey, fyear, firm_efficiency),
    by = c("gvkey", "fyear")
  )

# check the result
dim(ma_data)

# check how many efficiency values are missing
sum(is.na(ma_data$firm_efficiency))

# quick look at the variable
summary(ma_data$firm_efficiency)


# --------------------------------------------------
# 3. Create the missing second-stage variables
# --------------------------------------------------

ma_data <- ma_data %>%
  mutate(
    # create 2-digit industry code
    industry = floor(sic / 100),
    
    # create log of firm age
    ln_age = ifelse(!is.na(age) & age > 0, log(age), NA_real_)
  ) %>%
  group_by(industry, fyear) %>%
  mutate(
    # calculate total sales in each industry-year
    industry_sales = sum(sale, na.rm = TRUE),
    
    # calculate market share
    market_share = ifelse(industry_sales > 0, sale / industry_sales, NA_real_)
  ) %>%
  ungroup() %>%
  mutate(
    # calculate free cash flow
    free_cash_flow = ifelse(!is.na(oancf) & !is.na(capx), oancf - capx, NA_real_),
    
    # create free cash flow indicator
    fcf_indicator = ifelse(!is.na(free_cash_flow) & free_cash_flow >= 0, 1, 0)
  )

# check the newly created variables
summary(ma_data$ln_age)
summary(ma_data$market_share)
table(ma_data$fcf_indicator, useNA = "ifany")

# --------------------------------------------------
# 4. Remove problematic market share values
# --------------------------------------------------

ma_data <- ma_data %>%
  mutate(
    market_share = ifelse(market_share < 0, NA_real_, market_share)
  )

summary(ma_data$market_share)

# --------------------------------------------------
# 5. Prepare dataset for second-stage regression
# --------------------------------------------------

stage2_data <- ma_data %>%
  select(
    gvkey,
    fyear,
    industry,
    firm_efficiency,
    size,          # log(total assets)
    market_share,
    fcf_indicator,
    ln_age
  ) %>%
  drop_na()

# check dataset
dim(stage2_data)
summary(stage2_data$firm_efficiency)
summary(stage2_data$size)
summary(stage2_data$market_share)

# --------------------------------------------------
# 6. Run Tobit regression (second stage)
# --------------------------------------------------

ma_tobit <- tobit(
  firm_efficiency ~ size + market_share + fcf_indicator + ln_age + factor(fyear),
  left = 0,
  right = 1,
  data = stage2_data
)

summary(ma_tobit)

# --------------------------------------------------
# 7. Calculate managerial ability score (MA score)
# --------------------------------------------------

# predicted efficiency from Tobit model
stage2_data$predicted_efficiency <- predict(ma_tobit, newdata = stage2_data)

# MA score = residual
stage2_data$ma_score <- stage2_data$firm_efficiency - stage2_data$predicted_efficiency

# check distribution
summary(stage2_data$ma_score)

hist(stage2_data$ma_score, breaks = 50)

# --------------------------------------------------
# 8. Merge MA score back to the full dataset
# --------------------------------------------------

ma_final <- ma_data %>%
  left_join(
    stage2_data %>% select(gvkey, fyear, ma_score),
    by = c("gvkey", "fyear")
  )

# check MA score in final dataset
summary(ma_final$ma_score)
sum(is.na(ma_final$ma_score))
dim(ma_final)

# --------------------------------------------------
# 9. Save final dataset with MA score
# --------------------------------------------------

write_csv(ma_final, "compustat_with_ma_score.csv")