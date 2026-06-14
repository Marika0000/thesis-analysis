
library(readr)
library(dplyr)

data_age = read_csv("firmage.csv")

data_age = data_age %>%
  group_by(gvkey) %>%
  mutate(age = fyear - min(fyear) + 1)

age_dataset = data_age %>%
  select(gvkey, fyear, age)

write_csv(age_dataset, "firm_age_dataset.csv")
