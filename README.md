# Replication Code - Master's Thesis

Empirical analysis of innovation, managerial ability, and firm resilience during economic crises.

## Structure

```
gfc/     - Global Financial Crisis (2008-2009)
covid/   - COVID-19 crisis (2020)
```

## Pipeline

Run scripts in this order:

1. `01_construct_firm_age.R` - constructs firm age from first Compustat appearance
2. `01_data_cleaning.R` - cleans Compustat data, constructs main variables
3. `02_dea_prep.R` - prepares DEA input data
4. `03_dea.ipynb` - runs input-oriented DEA by industry-year (stage 1 of MA score)
5. `04_ma_score.R` - Tobit regression, computes managerial ability score as residual (stage 2)
6. `05_crisis_variables.R` - constructs resistance and recovery variables, winsorizes variables
7. `06_analysis.R` - regression tables, descriptive statistics, robustness checks (GFC only)
8. `07_robustness_full_sample.R` - robustness check on full sample without decline restriction (GFC only)

## Data

Raw data is from **Compustat North America** and is not included due to licensing. Place input files in the respective folder before running.

Required files: `Compustat_data_GFC.csv` / `Compustat_data.csv`, `firmage.csv`, `roa.csv` (GFC only)

## Dependencies

**R:** `tidyverse`, `readr`, `fixest`, `AER`, `psych`, `modelsummary`, `flextable`, `officer`, `performance`

**Python:** `numpy`, `pandas`, `deap`

## Methodology

Managerial ability score follows Demerjian, Lev & McVay (2012): two-stage DEA + Tobit approach. Crisis resilience is measured as (1) resistance - ROA change from pre-crisis average to shock year, and (2) recovery time - years to return to pre-crisis ROA level.
