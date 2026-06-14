
library(tidyverse)
library(readr)

data_initial <- read_csv("Compustat_data_GFC.csv")

sample_table <- tibble(
  step = character(),
  description = character(),
  remaining_firms = numeric(),
  firm_year_observations = numeric()
)

# checking the data
head(data_initial)
names(data_initial)
glimpse(data_initial)

# initially 108077 firm-year observations and 25 variables
dim(data_initial)

# distinct firms
n_distinct(data_initial$gvkey)

sample_table <- bind_rows(
  sample_table,
  tibble(
    step = "1",
    description = "The original dataset downloaded from Compustat North America.",
    remaining_firms = n_distinct(data_initial$gvkey),
    firm_year_observations = nrow(data_initial)
  )
)

# data range
range(data_initial$fyear, na.rm = TRUE)

# --------------------------------------------------
# 1. Check missing values in key variables
# --------------------------------------------------

sum(is.na(data_initial$xrd))      # R&D
sum(is.na(data_initial$sale))     # sales
sum(is.na(data_initial$ni))       # net income
sum(is.na(data_initial$at))       # total assets
sum(is.na(data_initial$dltt))     # long-term debt
sum(is.na(data_initial$dlc))      # short-term debt
sum(is.na(data_initial$act))      # current assets
sum(is.na(data_initial$lct))      # current liabilities
sum(is.na(data_initial$sic))      # industry code

# observations available for variable construction
sum(!is.na(data_initial$xrd) & !is.na(data_initial$sale))
sum(!is.na(data_initial$ni) & !is.na(data_initial$at))
sum(!is.na(data_initial$dltt) & !is.na(data_initial$dlc) & !is.na(data_initial$at))
sum(!is.na(data_initial$act) & !is.na(data_initial$lct))

# --------------------------------------------------
# 2. Remove exact duplicates and solve firm-year duplicates
# --------------------------------------------------

# check duplicates at firm-year level
data_initial %>%
  count(gvkey, fyear) %>%
  filter(n > 1)

# remove exact duplicate rows
data_initial <- data_initial %>%
  distinct()

# keep one observation per firm-year
# keep the row with the smallest number of missing values
data_initial <- data_initial %>%
  mutate(na_count = rowSums(is.na(.))) %>%
  group_by(gvkey, fyear) %>%
  arrange(na_count, .by_group = TRUE) %>%
  slice(1) %>%
  ungroup() %>%
  select(-na_count)

sample_table <- bind_rows(
  sample_table,
  tibble(
    step = "2",
    description = "Removal of duplicate observations.",
    remaining_firms = n_distinct(data_initial$gvkey),
    firm_year_observations = nrow(data_initial)
  )
)

# check again
data_initial %>%
  count(gvkey, fyear) %>%
  filter(n > 1)

# --------------------------------------------------
# 3. Exclude financial firms
# proposal says non-financial firms only
# SIC 6000-6999 = financial firms
# --------------------------------------------------

data_initial <- data_initial %>%
  mutate(sic = as.numeric(sic)) %>%
  filter(is.na(sic) | !(sic >= 6000 & sic <= 6999))

sample_table <- bind_rows(
  sample_table,
  tibble(
    step = "3",
    description = "Exclusion of financial firms.",
    remaining_firms = n_distinct(data_initial$gvkey),
    firm_year_observations = nrow(data_initial)
  )
)

# --------------------------------------------------
# 4. Create variables
# --------------------------------------------------

# treat missing R&D as zero
data_initial <- data_initial %>%
  mutate(xrd = ifelse(is.na(xrd), 0, xrd))

# return on assets
data_initial <- data_initial %>%
  mutate(roa = ifelse(!is.na(ni) & !is.na(at) & at > 0, ni / at, NA))

# R&D intensity
data_initial <- data_initial %>%
  mutate(rd_intensity = ifelse(!is.na(sale) & sale > 0, xrd / sale, NA))

# firm size
data_initial <- data_initial %>%
  mutate(size = ifelse(!is.na(at) & at > 0, log(at), NA))

# leverage
data_initial <- data_initial %>%
  mutate(leverage = ifelse(!is.na(dltt) & !is.na(dlc) & !is.na(at) & at > 0,
                           (dltt + dlc) / at, NA))

# liquidity = current ratio
data_initial <- data_initial %>%
  mutate(liquidity = ifelse(!is.na(act) & !is.na(lct) & lct > 0, act / lct, NA))

sample_table <- bind_rows(
  sample_table,
  tibble(
    step = "4",
    description = "Construction of main variables.",
    remaining_firms = n_distinct(data_initial$gvkey),
    firm_year_observations = nrow(data_initial)
  )
)

# --------------------------------------------------
# 5. Add firm age
# --------------------------------------------------

age_dataset <- read_csv("firm_age_dataset.csv")

age_dataset <- age_dataset %>%
  group_by(gvkey, fyear) %>%
  summarise(age = first(age), .groups = "drop")

data_initial <- data_initial %>%
  left_join(age_dataset, by = c("gvkey", "fyear"))

sample_table <- bind_rows(
  sample_table,
  tibble(
    step = "5",
    description = "Data cleaning and treatment of missing values.",
    remaining_firms = n_distinct(data_initial$gvkey),
    firm_year_observations = nrow(data_initial)
  )
)

# --------------------------------------------------
# 6. Quick checks of created variables
# --------------------------------------------------

summary(data_initial$roa)
summary(data_initial$rd_intensity)
summary(data_initial$size)
summary(data_initial$leverage)
summary(data_initial$liquidity)
summary(data_initial$age)

sum(is.na(data_initial$roa))
sum(is.na(data_initial$rd_intensity))
sum(is.na(data_initial$size))
sum(is.na(data_initial$leverage))
sum(is.na(data_initial$liquidity))
sum(is.na(data_initial$age))

complete_main_vars <- data_initial %>%
  filter(
    !is.na(roa),
    !is.na(rd_intensity),
    !is.na(size),
    !is.na(leverage),
    !is.na(liquidity),
    !is.na(age)
  )

nrow(complete_main_vars)
n_distinct(complete_main_vars$gvkey)

# final dimensions
dim(data_initial)
n_distinct(data_initial$gvkey)
range(data_initial$fyear, na.rm = TRUE)

summary(data_initial$roa)
summary(data_initial$rd_intensity)
summary(data_initial$leverage)

# --------------------------------------------------
# 8. Save cleaned dataset
# --------------------------------------------------

write_csv(data_initial, "compustat_cleaned.csv")

sample_table
write_csv(sample_table, "sample_construction_steps_part1.csv")