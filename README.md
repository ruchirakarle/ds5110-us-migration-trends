# Potential Domestic Migration Trends Without COVID in the United States

DS 5110 Project: Forecasting U.S. domestic migration trends in the absence of COVID-19 using IRS SOI migration data.

## Team
- Ruchira R. Karle
- Divanni S. Polanco Santana
- Sanika Kulkarni
- Wei Jen Huang
- Dhruhi S. Patel

## Abstract
This project explores how domestic migration in the United States changed during the COVID-19 pandemic, since the rise of remote work and the increasing cost of living may have changed where people choose to live. Using IRS data on tax-filing households moving between states, the team compared migration before the pandemic (2017–2019) with the pandemic and recovery years (2020–2022), looked at the incomes of households moving in and out, and built a regression model on pre-pandemic trends to estimate what migration might have looked like without the pandemic. The project finds that Florida, Texas, North Carolina, South Carolina, and Tennessee gained the most households overall (more moving in than out) after 2020, while California, New York, Illinois, Massachusetts, and New Jersey lost the most. While California and New York lost more households than the model expected and Florida and Tennessee gained more, all ten states were back within the expected range by 2022. 

## Project Goals
- Compare U.S. domestic migration before (2017–2019) and after (2020–2022) the COVID-19 pandemic
- Identify the 10 states with the highest inflows and outflows of households
- Focus on the top 5 net gaining and top 5 net losing states, including California, New York and Massachusetts (home to Los Angeles, New York City and Boston)
- Compare the incomes of households moving into and out of these states
- Forecast what migration would have looked like without the pandemic, and compare the forecast with actual data

## Data
IRS Statistics of Income (SOI) Migration Data, state-to-state inflow and outflow files, 1990–1991 through 2022–2023:
https://www.irs.gov/statistics/soi-tax-stats-migration-data

Data files are **not** stored in this repository because of their size. The cleaning scripts in `R/` download the IRS files automatically.

**Key definitions**
- `year` is the first year of each IRS pair (e.g. `2019` = the 2019–2020 file).
- Pre-COVID = 2017–2019; post-COVID = 2020–2022.
- `n1` = number of tax returns (≈ households), `n2` = number of exemptions (≈ people), `agi` = adjusted gross income in thousands of dollars.
- `net_rate` = net households moving in, per 1,000 households who stayed.

**Data notes**
- 1990–2010 come as one Excel file per state, with layouts that change across years; 2011–2022 come as CSV files.
- Income is available from 1992 onward and is not adjusted for inflation.
- The IRS hides small flows for privacy (`d` in Excel, `-1` in CSV). These are set to `NA` and flagged in a `suppressed` column.
- The IRS changed its methodology in 2011 and again in 2022, which can cause jumps that are not real migration. Both are flagged in the data (`new_series`, `series_2022`).
- Each year is checked so that total state-to-state inflow equals total outflow.

## How to Reproduce
Requirements: R (4.4 or later) with the packages `tidyverse`, `readxl`, `scales` and `usmap`.

```r
install.packages(c("tidyverse", "readxl", "scales", "usmap"))
```

1. Clone or download this repository and open it as an RStudio project, so the working directory is the repository root.
2. Build the shared data (the first run downloads and cleans all years, which takes several minutes):
   ```r
   source("R/00_setup.R")
   ```
3. Run the analysis scripts in order:
   ```r
   source("R/01_top10_states.R")
   source("R/02_trends_maps.R")
   source("R/03_income_patterns.R")
   source("R/04_forecast_model.R")
   source("R/05_evaluation.R")
   ```

Figures are saved to `figures/` and tables to `tables/`.

## Scripts

**Data cleaning** (each downloads its IRS files and saves cleaned CSVs to `data/clean/`)

| Script | Years |
| --- | --- |
| `R/clean_old_1990_1994.R` | 1990–1994 |
| `R/clean_old_1995_1999.R` | 1995–1999 |
| `R/clean_old_2000_2003.R` | 2000–2003 |
| `R/clean_old_2004.R` | 2004 |
| `R/clean_old_2005_2010.R` | 2005–2010 |
| `R/clean_new_2011_2022.R` | 2011–2022 |

**Shared setup**

| Script | Purpose |
| --- | --- |
| `R/build_panel.R` | Runs the cleaning scripts if needed and builds `data/clean/state_panel.csv` (one row per state per year, 1990–2022) |
| `R/00_setup.R` | Loads the panel and defines the shared years, focus states, colors and figure style; every analysis script starts with it |

**Analysis**

| Script | Question | Outputs |
| --- | --- | --- |
| `R/01_top10_states.R` | Which states have the most households moving in and out, before vs after COVID? | Figure 1a–c, Tables 1a–b |
| `R/02_trends_maps.R` | How has net migration changed from 1990 to 2022, and where? | Figures 2a–b |
| `irs_net_migration_maps.twbx` | Which states had the highest/lowest net migration, pre vs. post-COVID? | Figures 3a–f |
| `R/03_income_patterns.R` | Are higher-income households leaving the losing states? | Figures 4a–b, Tables 4a–b |
| `R/04_forecast_model.R` | What would migration have looked like without COVID? | Figure 5, forecasts |
| `R/05_evaluation.R` | Is the model accurate, and did COVID push migration outside the forecast? | Tables 1–2, Figure 6 |

## Methods Summary
The forecasting model is a linear regression of each state's net migration rate on a state-specific trend, with an indicator for the 2011 IRS method change. It is trained on 1990–2015 and tested on 2016–2019 against a "no change" baseline (RMSE and MAE). It is then refit on 1990–2019 to forecast 2020–2022 with 95% prediction intervals. A state's post-COVID migration is considered different from its pre-COVID trend when the actual value falls outside the prediction interval.

## Repository Structure
- `R/` – Data download, cleaning, analysis and modeling scripts
- `Tableau/` – Tableau workbook file with map visualizations
- `figures/` – Final figures (PNG)
- `tables/` – Result tables (CSV)
- `report/` – Final report
- `data/` – Raw and cleaned data, created by the scripts (not tracked by Git)

## Tableau Live Dashboard
Access the Tableau live dashboard with map visualizations using [this link](https://public.tableau.com/shared/RYTST84M2?:display_count=n&:origin=viz_share_link).

## Limitations
- The data cover only households that file tax returns.
- The data show where people moved, not why.
- Results are associations, not causal effects.
