# Replication package: "Economic Instability and Poverty"

Natasha A. D'Cruze, Joshua D. Merfeld and Jonathan Morduch

Corresponding author: Jonathan Morduch (jonathan.morduch@nyu.edu)

## Contents

| Folder | What it holds |
|---|---|
| `code/` | `replication_economic_instability_and_poverty.R`, the single script that reproduces every table and figure in the paper and the SI Appendix |
| `data/` | `cpi_116.xlsx`, the state-level Consumer Price Index (rural and urban) published by the Ministry of Statistics and Programme Implementation (MoSPI), used to deflate income and expenditure |
| `figures/main/` | Figures 1 to 4 of the paper, as produced by the script |
| `figures/SI/` | SI Appendix figures produced by the script |
| `tables/main/` | Output files for Tables 1 and 2 and the numbers behind Figure 4 |
| `tables/SI/` | Output files for SI Appendix tables |

## Data access

The analysis uses the Consumer Pyramids Household Survey (CPHS) collected by the Centre for Monitoring Indian Economy (CMIE). The CPHS microdata are proprietary and licensed by CMIE through its Consumer Pyramids dx service (consumerpyramidsdx.cmie.com). We are not permitted to redistribute them. Researchers can obtain the same files from CMIE by subscription.

The script needs three sets of CPHS monthly files (CSV), covering the reference months January 2022 to December 2024:

- Consumption pyramids files (monthly household expenditure, weights and household characteristics)
- Income pyramids files (monthly household income)
- Aspirational India files (household characteristics, including borrowing)

The script drops any months after December 2024, so files covering later months can stay in the folders.

The CPI file is public data and is included in `data/`.

## Setup

1. Place the CPHS files in one folder with three subfolders:

   ```
   <DATA_DIR>/
       consumption/
       income/
       aspirational/
   ```

2. Copy `data/cpi_116.xlsx` into the project folder (`BASE_DIR` below).

3. Open the script and fill in the three paths at the top:

   ```r
   BASE_DIR    <- ""   # project folder; all outputs are saved here; must contain cpi_116.xlsx
   DATA_DIR    <- ""   # folder with the consumption/, income/ and aspirational/ subfolders
   SCRIPT_PATH <- ""   # full path to the script itself (section 4.1 re-runs sections 2.5 and 2.6 from it)
   ```

4. Packages. The script checks for all required packages (and the packages they depend on) and installs any that are missing from CRAN before loading them. The packages used are data.table, Hmisc, survey, broom, fixest, patchwork, readr, readxl, openxlsx, purrr, stringr, scales, ggplot2, tidyr, lubridate, dplyr, ggnewscale and hexbin.

## Running the script

Run the script from top to bottom in a fresh R session. It is organised in four parts:

| Part | What it does |
|---|---|
| Part 1 | Builds the analysis data: merges the CPHS files, keeps accepted interviews, deflates, trims, keeps anchor months, builds weights and saves `filtered_income_exp_data.rds` |
| Part 2 | Tables and figures in the main paper |
| Part 3 | Numbers quoted in the text |
| Part 4 | SI Appendix tables and figures |

Notes:

- Part 1 reads several million household-month records and needs substantial memory. If memory is limited, run it in chunks; objects carry over between chunks.
- Section 3.2 re-reads the raw 2024 consumption files and is slow. It produces only population totals quoted in the text.
- Section 4.1 re-runs sections 2.5 and 2.6 with CMIE's non-response adjustment factor. It writes its outputs to a subfolder `SI_nonresponse/` so the main Table 1 and 2 files are not overwritten. It leaves the in-memory Table 1 and 2 objects holding the non-response versions; re-running sections 2.5 and 2.6 afterwards restores the main versions in memory.
- Sections 2.4b and 2.7 (Figures 3 and 4) read `filtered_income_exp_data.rds`, which Part 1 saves in `BASE_DIR`.

## Where each exhibit comes from

### Main paper

| Exhibit | Script section | Output |
|---|---|---|
| Figure 1: Median income CV by occupation | 2.1 | `25Oct_medianIncomeCV_by_occupation_ranked_medianExp_HHYears.png` |
| Table 1: Poverty exposure, 2024 | 2.5 | `<date>_poverty_exposure_2024_both_definitions.xlsx`, sheet "World Bank $3" |
| Figure 2: Fraction of the year in poverty by occupation group | 2.3 | `<date>_timecount_world_bank_four_groups.png` |
| Figure 3: Worst and best wave vs. household-year average | 2.4b | `figure4.png` |
| Table 2: Poverty measures based on average, worst wave, best wave and timecount, 2024 | 2.6 (settings in 2.4) | `worst_wave_poverty_measures_table.xlsx` |
| Figure 4: Changes in poverty due to variance reduction | 2.7 | `figure5.png`, numbers in `figure5_numbers.csv` |
| Numbers quoted in the text | 2.1, Part 3 | printed to the console |

In Table 2, "worst (best) wave as share of average" is the weighted mean of worst (best) wave expenditure divided by the weighted mean of household-year average expenditure (the rows labelled "ratio of averages, Table 2" in the script output).

### SI Appendix

| Exhibit | Script section | Output |
|---|---|---|
| Table S1: Descriptive statistics for household-year CVs | 3.3 | `CV_descriptive_table_weighted.xlsx` |
| Figure S1: Income CV minus expenditure CV by occupation | 4.2 | `25May_CVGap_IncomeMinusExp_by_occupation_ranked_medianExp_HHYears.png` |
| Figure S2: Income and expenditure CV vs log expenditure | 2.2 | `25Oct_income_and_expenditure_CV_faceted_with_nonag_line.png` |
| Tables S2 and S3: Borrowing regressions | 4.4 | printed to the console |
| Table S4: Poverty exposure across household-waves, 2024 | 4.6 | `SI_poverty_exposure_household_waves_2024.xlsx` |
| Table S5: Household composition, World Bank line | 4.3 | `sample_composition_and_2024_poverty_<date>.xlsx`, sheet "2 WB expenditure" |
| Figure S3: Poverty exposure pie charts, 2024 | 4.3 | `2024_WB_poverty_exposure_pies.png` |
| Table S6: Poverty exposure, relative poverty line (robustness) | 2.5 | `<date>_poverty_exposure_2024_both_definitions.xlsx`, sheet "Relative 60 percent" |
| Table S7: Household composition, relative line | 4.3 | `sample_composition_and_2024_poverty_<date>.xlsx`, sheet "3 Relative expenditure" |
| Table S8: Sample composition across analysis stages | 4.3 | `sample_composition_and_2024_poverty_<date>.xlsx`, sheet "1 Sample composition" |
| Figures S6 to S8: Robustness using all months | 4.5 | `Sensitivity_allMonths_untrimmed_*.png` |
| Table S12: Construction of the analysis sample | Part 1 (section 1.2) | printed to the console as "SI sample-construction table" |
| Tables S13 and S14: Tables 1 and 2 with the non-response adjustment factor | 4.1 | files in `SI_nonresponse/` (included here as `SI_Table_S13_*.xlsx` and `SI_Table_S14_*.xlsx`) |

Not produced by the script: Figure S4 (interview schedule diagram, drawn in LaTeX), Figure S5 (seam bias by month of interview), and Tables S9, S10, S11 and S15 (taken from CMIE's survey documentation and response-rate statistics).
