rm(list = ls())

# ============================================================================================================
# Replication code for "Economic Instability and Poverty" (D'Cruze, Merfeld and Morduch)
# Data: CMIE Consumer Pyramids Household Survey (CPHS), reference months January 2022 to December 2024.
# The CPHS microdata are proprietary and must be obtained from CMIE (consumerpyramidsdx.cmie.com).
#
# Before running, fill in the three paths below.
#   BASE_DIR    : project folder. Outputs (tables, figures, .rds files) are saved here.
#                 Place the MoSPI state-level CPI file (cpi_116.xlsx) in this folder.
#   DATA_DIR    : folder with the CPHS files, in three subfolders: consumption/, income/ and aspirational/.
#   SCRIPT_PATH : full path to this script file (section 4.1 re-runs sections 2.5 and 2.6 from it).
#
# Structure: Part 1 builds the analysis data; Part 2 makes the main-paper tables and figures;
# Part 3 computes numbers quoted in the text; Part 4 makes the SI tables and figures.
# ============================================================================================================

BASE_DIR    <- ""
DATA_DIR    <- ""
SCRIPT_PATH <- ""


# Package Imports (all packages for the whole script are loaded here).
# Order matters: packages loaded later win when two packages share a function name,
# so dplyr and lubridate are loaded last (e.g. dplyr::first, lubridate::year).
# ggnewscale is not loaded but must be installed: Josh's Figure 4 calls it as ggnewscale::new_scale_fill().
# Install any missing packages first (includes helper packages that Hmisc and Josh's Figure 4 need).
needed_packages <- c("data.table", "Hmisc", "base64enc", "survey", "broom", "fixest", "patchwork",
                     "readr", "readxl", "openxlsx", "purrr", "stringr", "scales", "ggplot2",
                     "tidyr", "lubridate", "dplyr", "ggnewscale", "hexbin")
# Also check the packages these depend on (e.g. Hmisc needs htmltools and base64enc).
needed_packages <- unique(c(needed_packages, unlist(tools::package_dependencies(
  needed_packages, db = installed.packages(), which = c("Depends", "Imports"), recursive = TRUE))))
missing_packages <- needed_packages[!needed_packages %in% rownames(installed.packages())]
# repos is set so R does not stop to ask which download site (CRAN mirror) to use.
if (length(missing_packages) > 0) install.packages(missing_packages, repos = "https://cloud.r-project.org")
cat("Packages still missing:", setdiff(needed_packages, rownames(installed.packages())), "\n")

library(data.table)
library(Hmisc)
library(survey)
library(broom)
library(fixest)
library(grid)
library(patchwork)
library(readr)
library(readxl)
library(openxlsx)
library(purrr)
library(stringr)
library(scales)
library(ggplot2)
library(tidyr)
library(lubridate)
library(dplyr)

setwd(BASE_DIR)
getwd()





##################################################################################################################################
##################################################################################################################################
#                                                                                                                                #
#                                  ============================================================                                  #
#                                                          PART 1: DATA                                                          #
#                            Create the dataset | Poverty flags | Trimming | Anchor months | Weights                             #
#                                  ============================================================                                  #
#                                                                                                                                #
##################################################################################################################################
##################################################################################################################################

##################################################################################################################################
#                                                                                                                                #
#                                 1.1 Creating the dataset (income + consumption + aspirational)                                 #
#                                                                                                                                #
##################################################################################################################################

#####################################
#                                   #
#       COLUMN DIAGNOSTIC HELPER    #
#                                   #
#####################################

get_column_diagnostics = function(folder_path, dataset_type) {
  files = list.files(folder_path, full.names = TRUE)
  col_list = lapply(files, function(f) colnames(read_csv(f, n_max = 0, show_col_types = FALSE)))
  
  all_cols = Reduce(union, col_list)
  common_cols = Reduce(intersect, col_list)
  presence_counts = sapply(all_cols, function(col) sum(sapply(col_list, \(x) col %in% x)))
  
  diag_df = data.frame(
    dataset_type = dataset_type,
    column_name = all_cols,
    present_in_files = presence_counts,
    missing_in_files = length(files) - presence_counts,
    total_files = length(files),
    generated_on = Sys.Date(),
    stringsAsFactors = FALSE
  )
  
  successful = diag_df %>% filter(missing_in_files == 0)
  failed = diag_df %>% filter(missing_in_files > 0)
  
  list(successful = successful, failed = failed, common_cols = common_cols)
}

###############################
#                             #
#      CONSUMPTION DATA       #
#                             #
###############################

# Setting up the Merge (columns + file names)
consumption_folder = file.path(DATA_DIR, "consumption")
consumption_result = get_column_diagnostics(consumption_folder, "CONSUMPTION")
filenames = list.files(consumption_folder, full.names = TRUE)

# Defining columns we want to keep
keep_cols = c("HH_ID", "STATE", "MONTH", "DISTRICT", "REGION_TYPE", "MONTH_SLOT", "MONTH", "RESPONSE_STATUS",
              "R_HH_WGT_FOR_COUNTRY_MS", "STRATUM", "PSU_ID",
              "AGE_GROUP", "OCCUPATION_GROUP", "EDU_GROUP", "GENDER_GROUP", "SIZE_GROUP",
              "TOT_EXP", "ADJ_TOT_EXP", "M_EXP_FOOD", "ADJ_M_EXP_FOOD", "M_EXP_APPLIANCES",  "M_EXP_EMI_FOR_DURABLES",
              "M_EXP_CLOTHING_N_FOOTWEAR", "M_EXP_RECREATION", "M_EXP_OTH_TAXES" , "M_EXP_EDU", "M_EXP_HEALTH", "M_EXP_RESTAURANTS")

# Keeping only those that actually exist in all files
selected_columns = intersect(consumption_result$common_cols, keep_cols)

# Loading + Merging the Data
data = lapply(filenames, function (x) read.csv(file=x, sep = ",", header= TRUE)[selected_columns])

for (i in 1:length(data)){
  data[[i]]= cbind(data[[i]],filenames[i]) # concatenating the columns
}

data = bind_rows(data) # same process with the rows
data = subset(data,RESPONSE_STATUS=="Accepted") # subset the accepted responses

cat("Unique Household Ids of Overall Data: ", length(unique(data$HH_ID)), "\n")

# Date Conversion (will be helpful in date manipulation)
data = data %>%
  mutate(
    MONTH_DATE = dmy(paste0("01 ", MONTH)),
    MONTH_SLOT_DATE = dmy(paste0("01 ", MONTH_SLOT))
  )

## Note: Since both "MONTH" and "MONTH_SLOT" already contain year (Jan 2022, Feb 2022 etc.), this is enough

# Keeping only reference months up to Dec 2024
# (filtering on MONTH, not on files, so late-2024 months reported in early-2025 interviews are kept)
data = data %>% filter(MONTH_DATE <= as.Date("2024-12-01"))

###############################
#                             #
#         INCOME              #
#                             #
###############################

# Set Up for Income Data
income_folder = file.path(DATA_DIR, "income")
income_files = list.files(income_folder, full.names = TRUE)
income_result = get_column_diagnostics(income_folder, "INCOME")

# Defining columns we want to keep
keep_income_cols = c("HH_ID", "MONTH_SLOT", "MONTH", "RESPONSE_STATUS", "TOT_INC", "INC_OF_ALL_MEMS_FRM_ALL_SRCS", "INC_OF_ALL_MEMS_FRM_WAGES",
                     "INC_OF_ALL_MEMS_FRM_PENSION", "INC_OF_ALL_MEMS_FRM_DIVIDEND", "INC_OF_ALL_MEMS_FRM_INTEREST", "INC_OF_ALL_MEMS_FRM_FD_PF_INS",
                     "INC_OF_HH_FRM_ALL_SRCS", "INC_OF_HH_FRM_RENT", "INC_OF_HH_FRM_SELF_PRODN", "INC_OF_HH_FRM_PVT_TRF", "INC_OF_HH_FRM_GOVT_TRF",
                     "INC_OF_HH_FRM_IN_KIND_GOVT_TRF", "INC_OF_HH_FRM_NGO_TRF","INC_OF_HH_FRM_BIZ_PROFIT", "INC_OF_HH_FRM_ASSET_SALE", "INC_OF_HH_FRM_GAMBLING")

# Keeping only those that actually exist in all files
selected_income_columns = intersect(income_result$common_cols, keep_income_cols)

# Merging All Data
income_data <- lapply(income_files, function(x) {
  read_csv(x, show_col_types = FALSE)[, selected_income_columns]
}) %>% bind_rows()

# Filtering Out so only "Accepted"
income_data <- income_data %>%
  filter(RESPONSE_STATUS == "Accepted")

# Create a New Date Column (useful for merge)
income_data <- income_data %>%
  mutate(MONTH_DATE = dmy(paste0("01 ", MONTH)))

# Keeping only reference months up to Dec 2024
income_data <- income_data %>%
  filter(MONTH_DATE <= as.Date("2024-12-01"))


###########################################
#                                         #
#         MERGING INCOME + CONSUMPTION    #
#                                         #
###########################################

# Performing the Merge (by HH_ID and MONTH_DATE)
merged_data = data %>%
  left_join(income_data, by = c("HH_ID", "MONTH_DATE"), suffix = c("_cons", "_inc"))

cat("Unique Household Ids of Overall Data: ", length(unique(merged_data$HH_ID)), "\n")

#####################################
#                                   #
#         ASPIRATIONAL DATA         #
#                                   #
#####################################

# Setup of the Aspirational Data
aspirational_folder = file.path(DATA_DIR, "aspirational")
aspirational_files = list.files(aspirational_folder, full.names = TRUE)
aspirational_result = get_column_diagnostics(aspirational_folder, "ASPIRATIONAL")

keep_aspirational_cols = c("HH_ID", "WAVE_NO", "DATE_OF_INTERVIEW", "RESPONSE_STATUS", "HOUSES_OWNED",
                           "BOUGHT_HOUSE", "BOUGHT_REFRIGERATOR", "BOUGHT_AC", "BOUGHT_COOLER", "BOUGHT_WASHING_MACHINE", "BOUGHT_TV",
                           "BOUGHT_COMPUTER", "BOUGHT_CAR", "BOUGHT_TWO_WHEELER", "BOUGHT_GENSET_INVERTER", "BOUGHT_TRACTOR", "BOUGHT_CATTLE",
                           "HAS_SAVING_IN_FD", "HAS_SAVING_IN_PO", "HAS_SAVING_IN_NSC_BONDS", "HAS_SAVING_IN_KVP", "HAS_SAVING_IN_PF", "HAS_SAVING_IN_LIFE_INS",
                           "HAS_SAVING_IN_MF", "HAS_SAVING_IN_SHARES", "HAS_SAVING_IN_BIZ", "HAS_SAVING_IN_GOLD", "HAS_SAVING_IN_REAL_ESTATE",
                           "HAS_SAVING_IN_CHTFUND", "HAS_SAVING_IN_OTH_FIN_INSTR",
                           "BORR_FRM_BANK", "BORR_FRM_NBFC", "BORR_FRM_CC", "BORR_FRM_SHG", "BORR_FRM_MFI", "BORR_FRM_CHTFUND", "BORR_FRM_LENDER",
                           "BORR_FRM_EMPLOYER", "BORR_FRM_REL_FRNDS", "BORR_FRM_SHOPS", "BORR_FRM_OTH_SRCS",
                           "BORR_FOR_CONS_EXP", "BORR_FRM_BANK_FOR_CONS_EXP", "BORR_FRM_LENDER_FOR_CONS_EXP",
                           "BORR_FRM_EMPLOYER_FOR_CONS_EXP", "BORR_FRM_REL_FRNDS_FOR_CONS_EXP", "BORR_FRM_NBFC_FOR_CONS_EXP", "BORR_FRM_SHG_FOR_CONS_EXP",
                           "BORR_FRM_MFI_FOR_CONS_EXP", "BORR_FRM_CHTFUND_FOR_CONS_EXP", "BORR_FRM_CC_FOR_CONS_EXP", "BORR_FRM_SHOPS_FOR_CONS_EXP", "BORR_FRM_OTH_SRCS_FOR_CONS_EXP",
                           "BORR_FRM_UNKNOWN_FOR_CONS_EXP")

selected_aspirational_columns = intersect(
  aspirational_result$common_cols,
  keep_aspirational_cols
)


# Merging all Files (Stacking)
aspirational_data <- lapply(aspirational_files, function(file) {
  read_csv(file, show_col_types = FALSE)[, selected_aspirational_columns]
}) %>% bind_rows()

# Adding Wave Number to the merged_income_and_consumption_data
merged_data = merged_data %>%
  mutate(
    year = year(MONTH_DATE),
    month = month(MONTH_DATE),
    WAVE_NO = case_when(
      year == 2022 & month %in% 1:4  ~ 25,
      year == 2022 & month %in% 5:8  ~ 26,
      year == 2022 & month %in% 9:12 ~ 27,
      year == 2023 & month %in% 1:4  ~ 28,
      year == 2023 & month %in% 5:8  ~ 29,
      year == 2023 & month %in% 9:12 ~ 30,
      year == 2024 & month %in% 1:4  ~ 31,
      year == 2024 & month %in% 5:8  ~ 32,
      year == 2024 & month %in% 9:12 ~ 33,
      TRUE ~ NA_integer_
    )
  ) %>%
  select(-year, -month)

# Integrity check to verify month-to-wave mapping
merged_data %>%
  count(WAVE_NO, year(MONTH_DATE), month(MONTH_DATE)) %>%
  arrange(WAVE_NO)

# Performing Full Merge
final_merged_data = merged_data %>%
  left_join(aspirational_data, by = c("HH_ID", "WAVE_NO"))

cat("Unique Household Ids of Overall Data: ", length(unique(final_merged_data$HH_ID)), "\n")

# Creating lumpy expenditure variables + food expenditure

final_merged_data <- final_merged_data %>%
  mutate(
    
    # Sum together the expenditure categories we consider "lumpy"
    LUMPY_EXP =
      M_EXP_CLOTHING_N_FOOTWEAR +
      M_EXP_APPLIANCES +
      M_EXP_RECREATION +
      M_EXP_OTH_TAXES +
      M_EXP_EDU +
      M_EXP_HEALTH,
    
    # Create expenditure net of lumpy spending
    TOT_EXP_WITHOUT_LUMPY = TOT_EXP - LUMPY_EXP,
    
    # Create total food expenditure
    FOOD_EXP =
      M_EXP_FOOD +
      M_EXP_RESTAURANTS
    
  )


# Saving
saveRDS(final_merged_data, file.path(BASE_DIR, "final_merged_data.rds"))



##################################################################################################################################
#                                                                                                                                #
#                              1.2 Poverty flags | Trimming | Keeping only anchor months | Weights                               #
#                                                                                                                                #
##################################################################################################################################

#################################################
#                                               #
#    Temp check | checking duplicates (.x, .y)  #
#                                               #
#################################################

names(final_merged_data)[grepl("AVG_POOR|REL_AVG_POOR", names(final_merged_data))] # shows since we joined hh_summary twice, so the older annual World Bank variables got duplicated into .x and .y.
sum(final_merged_data$AVG_POOR_EXPENDITURE.x != final_merged_data$AVG_POOR_EXPENDITURE.y, na.rm = TRUE) # returns a 0 which means they are the same


#################################################
#                                               #
#    TASK 1. Creating poverty flags using World Bank threshold (dynamic)        #
#                                               #
#################################################


CPI_DATA_PATH = "cpi_116.xlsx"
OUTPUT_PATH = file.path("output", "final_data_with_poverty_flags_dynamic.csv")

POVERTY_LINE_USD_PER_PERSON_PER_DAY = 3.00
PPP_INR_PER_USD_2021 = 19.46895027
BASE_DATE = as.Date("2021-06-15")
BASE_YEAR = 2021
BASE_MONTH = 6


#################################################
#                                               #
#     1(a) Normalizing the Final Data + CPI     #
#                                               #
#################################################
cpi = read_excel(CPI_DATA_PATH)

final_merged_data = final_merged_data %>%
  mutate(
    STATE = str_trim(STATE),
    SECTOR = str_to_title(str_trim(REGION_TYPE)),
    YEAR = year(MONTH_DATE),
    MONTH = month(MONTH_DATE)
  )

cpi = cpi %>%
  rename_with(tolower) %>%
  mutate(
    STATE = str_trim(state),
    SECTOR = str_to_title(str_trim(sector)),
    YEAR = as.integer(year),
    MONTH = as.integer(month_code),
    index = as.numeric(index),
    inflation = as.numeric(inflation)
  ) %>%
  select(STATE, SECTOR, YEAR, MONTH, index, inflation)

#################################################
#                                               #
#    1(b) Compute Deflation (base = June 2021)    #
#                                               #
#################################################

cpi_base = cpi %>%
  filter (YEAR == BASE_YEAR, MONTH == BASE_MONTH) %>%
  select(STATE, SECTOR, CPI_BASE = index)


final_merged_data = final_merged_data %>%
  left_join(cpi, by = c("STATE", "SECTOR", "YEAR", "MONTH")) %>%
  left_join(cpi_base, by = c("STATE", "SECTOR"))

final_merged_data = final_merged_data %>%
  mutate(
    DEFLATE_FACTOR = CPI_BASE / index,
    DEFLATED_TOT_EXP = TOT_EXP * DEFLATE_FACTOR,
    DEFLATED_TOT_INC = TOT_INC * DEFLATE_FACTOR,
    DEFLATED_TOT_EXP_WITHOUT_LUMPY = TOT_EXP_WITHOUT_LUMPY * DEFLATE_FACTOR,
    DEFLATED_FOOD_EXP = FOOD_EXP * DEFLATE_FACTOR
  )

cat("\nRows with missing DEF_FACTOR: ", sum(is.na(final_merged_data$DEFLATE_FACTOR)), "\n")

#################################################
#                                               #
#    1(c) Compute Per-Capita                      #
#                                               #
#################################################
final_merged_data = final_merged_data %>%
  mutate(
    # deriving numeric household size from SIZE_GROUP_cons
    # (larger groups checked first so "11-15" is not caught by "^1")
    HH_SIZE = case_when(
      str_detect(SIZE_GROUP, "11-15") ~ 13,
      str_detect(SIZE_GROUP, "> 15") ~ 15,
      str_detect(SIZE_GROUP, "10\\+") ~ 11,
      str_detect(SIZE_GROUP, "8-10") ~ 9,
      str_detect(SIZE_GROUP, "^1") ~ 1,
      str_detect(SIZE_GROUP, "^2") ~ 2,
      str_detect(SIZE_GROUP, "^3") ~ 3,
      str_detect(SIZE_GROUP, "^4") ~ 4,
      str_detect(SIZE_GROUP, "^5") ~ 5,
      str_detect(SIZE_GROUP, "^6") ~ 6,
      str_detect(SIZE_GROUP, "^7") ~ 7,
      TRUE ~ NA_real_
    ),
    
    # per-capita deflated values
    PER_CAPITA_DEFLATED_EXP = DEFLATED_TOT_EXP / HH_SIZE,
    PER_CAPITA_DEFLATED_INC = DEFLATED_TOT_INC / HH_SIZE,
    PER_CAPITA_DEFLATED_EXP_WITHOUT_LUMPY = DEFLATED_TOT_EXP_WITHOUT_LUMPY / HH_SIZE,
    PER_CAPITA_DEFLATED_FOOD_EXP = DEFLATED_FOOD_EXP / HH_SIZE
  )
#################################################
#                                               #
#    1(d) Poverty Classification (monthly)        #
#                                               #
#################################################

final_merged_data = final_merged_data %>%
  mutate(
    DAYS_IN_MONTH = lubridate::days_in_month(MONTH_DATE),
    
    POVERTY_LINE_MONTHLY = POVERTY_LINE_USD_PER_PERSON_PER_DAY *
      PPP_INR_PER_USD_2021 *
      DAYS_IN_MONTH,
    
    POOR_EXPENDITURE = PER_CAPITA_DEFLATED_EXP < POVERTY_LINE_MONTHLY,
    POOR_INCOME = PER_CAPITA_DEFLATED_INC < POVERTY_LINE_MONTHLY
  )


#################################################
#                                               #
#    1(e) Average Poverty Classification          #
#                                               #
#################################################

# Step 1: Compute household-level annual averages
hh_summary = final_merged_data %>%
  group_by(HH_ID) %>%
  summarise(
    AVG_PER_CAPITA_DEFLATED_EXP = mean(PER_CAPITA_DEFLATED_EXP, na.rm = TRUE),
    AVG_PER_CAPITA_DEFLATED_INC = mean(PER_CAPITA_DEFLATED_INC, na.rm = TRUE),
    
    # average of dynamic poverty lines across months (dynamic)
    AVG_POVERTY_LINE = mean(POVERTY_LINE_MONTHLY, na.rm = TRUE),
    .groups = "drop"
  )

# Step 2: Annual poverty classification
hh_summary = hh_summary %>%
  mutate(
    AVG_POOR_EXPENDITURE = AVG_PER_CAPITA_DEFLATED_EXP < AVG_POVERTY_LINE,
    AVG_POOR_INCOME      = AVG_PER_CAPITA_DEFLATED_INC < AVG_POVERTY_LINE
  )

# Step 3: Merge back to df
final_merged_data = final_merged_data %>%
  left_join(hh_summary, by = "HH_ID")


#################################################
#                                               #
#   TASK 2: Creating poverty flags using the relative median threshold        #
#                                               #
#################################################


## 2(a) Create one common relative poverty cutoff based on median expenditure
rel_poverty_line_monthly = 0.6 * median(final_merged_data$PER_CAPITA_DEFLATED_EXP, na.rm = TRUE)

final_merged_data = final_merged_data %>%
  mutate(
    REL_POOR_EXP = PER_CAPITA_DEFLATED_EXP < rel_poverty_line_monthly,
    REL_POOR_INC = PER_CAPITA_DEFLATED_INC < rel_poverty_line_monthly
  )


## 2(b) Create one common annual cutoff based on median average expenditure
rel_poverty_line_annual = 0.6 * median(hh_summary$AVG_PER_CAPITA_DEFLATED_EXP, na.rm = TRUE)

hh_summary = hh_summary %>%
  mutate(
    REL_AVG_POOR_EXP = AVG_PER_CAPITA_DEFLATED_EXP < rel_poverty_line_annual,
    REL_AVG_POOR_INC = AVG_PER_CAPITA_DEFLATED_INC < rel_poverty_line_annual
  )

## 2(c) Merge back
final_merged_data = final_merged_data %>%
  left_join(hh_summary, by = "HH_ID")


#################################################
#                                               #
#   All-month person weight                     #
#   No trimming, no anchor-month restriction    #
#                                               #
#################################################

# ALL_MONTH_PERSON_WEIGHT is the monthly household survey weight
# scaled by household size. This gives a person-weighted monthly
# household observation.
#
# HH-year analyses below use the average of this monthly person weight
# across all observed months within a household-year.

final_merged_data_all_months <- final_merged_data %>%
  mutate(
    ALL_MONTH_PERSON_WEIGHT = R_HH_WGT_FOR_COUNTRY_MS * HH_SIZE
  ) %>%
  filter(
    !is.na(ALL_MONTH_PERSON_WEIGHT),
    ALL_MONTH_PERSON_WEIGHT > 0
  )


#################################################
#                                               #
#                      TASK 3: Winsorize        #
#                                               #
#################################################
# final_merged_data$PER_CAPITA_DEFLATED_EXP <- ifelse(
#  final_merged_data$PER_CAPITA_DEFLATED_EXP > quantile(final_merged_data$PER_CAPITA_DEFLATED_EXP, 0.99, na.rm = TRUE),
#  quantile(final_merged_data$PER_CAPITA_DEFLATED_EXP, 0.99, na.rm = TRUE),
#  ifelse(
#    final_merged_data$PER_CAPITA_DEFLATED_EXP < quantile(final_merged_data$PER_CAPITA_DEFLATED_EXP, 0.01, na.rm = TRUE),
#    quantile(final_merged_data$PER_CAPITA_DEFLATED_EXP, 0.01, na.rm = TRUE),
#    final_merged_data$PER_CAPITA_DEFLATED_EXP
#  )
#)

#################################################
#                                               #
#          TASK 3: Trim annual mean exp/inc     #
#                                               #
#################################################

# SI sample-construction table: Accepted interviews, Jan 2022-Dec 2024
sample_flow = (data.frame(
  Step = "1. Accepted interviews, Jan 2022-Dec 2024",
  Observations = nrow(final_merged_data),
  Households = n_distinct(final_merged_data$HH_ID)
))

trim_cutoffs <- hh_summary %>%
  summarise(
    exp_p01 = quantile(AVG_PER_CAPITA_DEFLATED_EXP, 0.01, na.rm = TRUE),
    exp_p99 = quantile(AVG_PER_CAPITA_DEFLATED_EXP, 0.99, na.rm = TRUE),
    inc_p01 = quantile(AVG_PER_CAPITA_DEFLATED_INC, 0.01, na.rm = TRUE),
    inc_p99 = quantile(AVG_PER_CAPITA_DEFLATED_INC, 0.99, na.rm = TRUE)
  )

hh_keep <- hh_summary %>%
  filter(
    AVG_PER_CAPITA_DEFLATED_EXP >= trim_cutoffs$exp_p01,
    AVG_PER_CAPITA_DEFLATED_EXP <= trim_cutoffs$exp_p99,
    AVG_PER_CAPITA_DEFLATED_INC >= trim_cutoffs$inc_p01,
    AVG_PER_CAPITA_DEFLATED_INC <= trim_cutoffs$inc_p99
  ) %>%
  select(HH_ID)

final_merged_data <- final_merged_data %>%
  semi_join(hh_keep, by = "HH_ID")

hh_summary <- hh_summary %>%
  semi_join(hh_keep, by = "HH_ID")

# SI sample-construction table: After trimming
sample_flow = rbind(sample_flow, data.frame(
  Step = "3. After trimming",
  Observations = nrow(final_merged_data),
  Households = n_distinct(final_merged_data$HH_ID)
))


#################################################
#                                               #
#   TASK 4: Keeping only anchor months data     #
#                                               #
#################################################

min_wave_number = 3

filtered_final_merged_data <- final_merged_data %>%
  mutate(
    MONTH_BEFORE_SLOT = MONTH_SLOT_DATE %m-% months(1)
  ) %>%
  filter(
    year(MONTH_DATE) == year(MONTH_BEFORE_SLOT),
    month(MONTH_DATE) == month(MONTH_BEFORE_SLOT)
  ) %>%
  
  # Keep only one anchored observation per household-wave
  group_by(HH_ID, WAVE_NO) %>%
  arrange(MONTH_DATE) %>%
  slice(1) %>%
  ungroup() %>%
  
  # Keep households observed in at least the minimum number of waves
  group_by(HH_ID) %>%
  filter(n_distinct(WAVE_NO) >= min_wave_number) %>%
  ungroup()

# SI sample-construction table: Anchor months, at least three waves
sample_flow = rbind(sample_flow, data.frame(
  Step = "4. Anchor months, at least three waves",
  Observations = nrow(filtered_final_merged_data),
  Households = n_distinct(filtered_final_merged_data$HH_ID)
))

# Sample + waves check
# number of households
n_distinct(filtered_final_merged_data$HH_ID)

# waves per household
filtered_final_merged_data %>%
  group_by(HH_ID) %>%
  summarise(n_waves = n_distinct(WAVE_NO)) %>%
  count(n_waves)

#################################################
#                                               #
#       TASK 5: Create final HH-level weight    #
#                                               #
#################################################

hh_final_weights <- filtered_final_merged_data %>%
  group_by(HH_ID) %>%
  summarise(
    AVG_MONTHLY_HH_WEIGHT = mean(R_HH_WGT_FOR_COUNTRY_MS, na.rm = TRUE),
    AVG_HH_SIZE = mean(HH_SIZE, na.rm = TRUE),
    FINAL_HH_WEIGHT = AVG_MONTHLY_HH_WEIGHT * AVG_HH_SIZE,
    .groups = "drop"
  )

filtered_final_merged_data <- filtered_final_merged_data %>%
  left_join(
    hh_final_weights %>%
      select(HH_ID, FINAL_HH_WEIGHT),
    by = "HH_ID"
  )

print(colnames(filtered_final_merged_data))

# Saving
saveRDS(filtered_final_merged_data, file.path(BASE_DIR, "filtered_final_merged_data.rds"))


#################################################
#                                               #
#   TASK : Common sample for descriptive stats  #
#                                               #
#################################################

filtered_income_exp_data <- filtered_final_merged_data %>%
  mutate(
    PER_CAPITA_RAW_EXP = TOT_EXP / HH_SIZE,
    PER_CAPITA_RAW_INC = TOT_INC / HH_SIZE,
    PER_CAPITA_RAW_FOOD_EXP = FOOD_EXP / HH_SIZE,
    
    LUMPY_SHARE = case_when(
      TOT_EXP > 0 ~ LUMPY_EXP / TOT_EXP,
      TRUE ~ NA_real_
    ),
    
    FOOD_SHARE = case_when(
      TOT_EXP > 0 ~ FOOD_EXP / TOT_EXP,
      TRUE ~ NA_real_
    )
  ) %>%
  filter(
    !is.na(TOT_EXP),
    !is.na(TOT_INC),
    !is.na(FOOD_EXP),
    !is.na(HH_SIZE),
    !is.na(PER_CAPITA_RAW_EXP),
    !is.na(PER_CAPITA_RAW_INC),
    !is.na(PER_CAPITA_RAW_FOOD_EXP),
    !is.na(DEFLATED_TOT_EXP),
    !is.na(DEFLATED_TOT_INC),
    !is.na(DEFLATED_FOOD_EXP),
    !is.na(PER_CAPITA_DEFLATED_EXP),
    !is.na(PER_CAPITA_DEFLATED_INC),
    !is.na(PER_CAPITA_DEFLATED_EXP_WITHOUT_LUMPY),
    !is.na(PER_CAPITA_DEFLATED_FOOD_EXP),
    !is.na(LUMPY_SHARE),
    !is.na(FOOD_SHARE),
    !is.na(FINAL_HH_WEIGHT),
    FINAL_HH_WEIGHT > 0
  )

cat("Final descriptive sample rows:", nrow(filtered_income_exp_data), "\n")

# SI sample-construction table: Complete records
sample_flow = rbind(sample_flow, data.frame(
  Step = "5. Complete records",
  Observations = nrow(filtered_income_exp_data),
  Households = n_distinct(filtered_income_exp_data$HH_ID)
))

cat("\nSI sample-construction table (SI C):\n"); print(sample_flow, row.names = FALSE)

# Sanity check to see how many times every household appears
table(table(filtered_final_merged_data$HH_ID))
table(table(filtered_income_exp_data$HH_ID))

# Saving
saveRDS(filtered_income_exp_data, file.path(BASE_DIR, "filtered_income_exp_data.rds"))






##################################################################################################################################
##################################################################################################################################
#                                                                                                                                #
#                                  ============================================================                                  #
#                                            PART 2: MAIN PAPER - TABLES AND FIGURES                                             #
#                                                  Figures 1-4, then Tables 1-2                                                  #
#                                  ============================================================                                  #
#                                                                                                                                #
##################################################################################################################################
##################################################################################################################################

##################################################################################################################################
#                                                                                                                                #
#                                 2.1 Figure 1: Median income CV by occupation (from final_CV.R)                                 #
#                                                                                                                                #
##################################################################################################################################

### 25 Oct (Edits to the figures in PNAS_main_revised_R&R.tex)
# ------------------------------------------------
# Ranked occupation plot (standalone)
# x = median income CV
# y = occupation groups ordered by median expenditure
# color = agricultural status
# size = weighted sample
# ------------------------------------------------


# (data already loaded above in Part B, so not re-read here)

agri_occ_summary <- filtered_income_exp_data %>%
  
  mutate(
    
    PANEL_YEAR = case_when(
      WAVE_NO %in% c(25,26,27) ~ 2022,
      WAVE_NO %in% c(28,29,30) ~ 2023,
      WAVE_NO %in% c(31,32,33) ~ 2024,
      WAVE_NO %in% c(34,35,36) ~ 2025,
      TRUE ~ NA_real_
    ),
    
    AGRI_GROUP = case_when(
      OCCUPATION_GROUP %in% c(
        "Agricultural Labourers",
        "Organised Farmers",
        "Small/Marginal Farmers"
      ) ~ "Agricultural HH",
      TRUE ~ "Non-agricultural HH"
    )
  ) %>%
  
  filter(
    !is.na(PANEL_YEAR),
    !is.na(AGRI_GROUP),
    !is.na(OCCUPATION_GROUP),
    !is.na(FINAL_HH_WEIGHT),
    FINAL_HH_WEIGHT > 0
  ) %>%
  
  group_by(
    HH_ID,
    PANEL_YEAR,
    AGRI_GROUP,
    OCCUPATION_GROUP
  ) %>%
  
  summarise(
    
    n_waves =
      n_distinct(WAVE_NO),
    
    hh_weight =
      mean(FINAL_HH_WEIGHT, na.rm = TRUE),
    
    mean_exp =
      mean(PER_CAPITA_DEFLATED_EXP, na.rm = TRUE),
    
    cv_inc =
      sd(PER_CAPITA_DEFLATED_INC, na.rm = TRUE) /
      mean(PER_CAPITA_DEFLATED_INC, na.rm = TRUE),
    
    cv_exp =
      sd(PER_CAPITA_DEFLATED_EXP, na.rm = TRUE) /
      mean(PER_CAPITA_DEFLATED_EXP, na.rm = TRUE),
    
    .groups = "drop"
    
  ) %>%
  
  filter(
    n_waves == 3,
    mean_exp > 0,
    !is.na(hh_weight),
    hh_weight > 0,
    is.finite(cv_inc),
    is.finite(cv_exp)
  ) %>%
  
  group_by(
    AGRI_GROUP,
    OCCUPATION_GROUP
  ) %>%
  
  summarise(
    
    n =
      n(),
    
    weighted_n =
      sum(hh_weight, na.rm = TRUE),
    
    median_cv_inc =
      as.numeric(
        Hmisc::wtd.quantile(
          cv_inc,
          weights = hh_weight,
          probs = 0.5,
          na.rm = TRUE
        )
      ),
    
    mean_cv_exp =
      weighted.mean(
        cv_exp,
        hh_weight,
        na.rm = TRUE
      ),
    
    mean_log_exp =
      weighted.mean(
        log(mean_exp),
        hh_weight,
        na.rm = TRUE
      ),
    
    median_exp =
      as.numeric(
        Hmisc::wtd.quantile(
          mean_exp,
          weights = hh_weight,
          probs = 0.5,
          na.rm = TRUE
        )
      ),
    
    .groups = "drop"
    
  ) %>%
  
  arrange(
    median_exp
  )

occupation_rank_plot_data <- agri_occ_summary %>%
  
  arrange(
    median_exp
  ) %>%
  
  mutate(
    
    occupation_label =
      OCCUPATION_GROUP,
    
    occupation_label =
      factor(
        occupation_label,
        levels = unique(occupation_label)
      )
  )

occupation_rank_plot <- ggplot(
  occupation_rank_plot_data,
  aes(
    x = median_cv_inc,
    y = occupation_label,
    color = AGRI_GROUP,
    size = weighted_n
  )
) +
  
  geom_point(
    alpha = 0.85
  ) +
  
  labs(
    
    title =
      "Median Income CV by Occupation Group",
    
    subtitle =
      "Occupation groups ordered by median monthly per-capita expenditure",
    
    x =
      "Median income coefficient of variation",
    
    y = "",
    
    color =
      "Agricultural status",
    
    size =
      "Weighted sample"
    
  ) +
  
  theme_minimal() +
  
  theme(
    plot.title =
      element_text(hjust=.5, size=20),
    
    plot.subtitle =
      element_text(hjust=.5, size=15),
    
    legend.position="right",
    
    axis.text.y=
      element_text(size=14),
    
    axis.text.x=
      element_text(size=13),
    
    axis.title.x=
      element_text(size=15),
    
    legend.title=
      element_text(size=14),
    
    legend.text=
      element_text(size=13)
  )

print(
  occupation_rank_plot
)

ggsave(
  "25Oct_medianIncomeCV_by_occupation_ranked_medianExp_HHYears.png",
  occupation_rank_plot,
  width=16,
  height=9,
  dpi=300
)

# ------------------------------------------------
# Numbers behind Figure 1: median income CV by occupation
# ------------------------------------------------

fig1_cv_numbers <- agri_occ_summary %>%
  select(OCCUPATION_GROUP, AGRI_GROUP, n, median_cv_inc) %>%
  arrange(desc(median_cv_inc)) %>%
  mutate(median_cv_inc = round(median_cv_inc, 3))

print(as.data.frame(fig1_cv_numbers))



##################################################################################################################################
#                                                                                                                                #
#             2.2 SI Figure S2: Income and expenditure CV vs log expenditure, by occupation group (from final_CV.R)              #
#                                                                                                                                #
##################################################################################################################################

# ==============================================================================
# FACETED FIGURE (standalone):
# Income CV and Expenditure CV vs Mean Monthly Per-Capita Expenditure
#
# Points:
#   Three agricultural occupation categories only (jittered)
#
# Regression lines:
#   Three agricultural occupation categories
#   One additional line for all non-agricultural households
#
# Facets:
#   Income CV / Expenditure CV (stacked)
#
# NOTE:
#   The plot still uses log(mean expenditure) on the x-axis internally,
#   so the shape of the graph does NOT change.
#   Only the x-axis labels are converted back into real expenditure values.
# ==============================================================================


# (data already loaded above in Part B, so not re-read here)

# ------------------------------------------------------------------------------
# 1. Construct household-year data
# ------------------------------------------------------------------------------

faceted_cv_plot_data <- filtered_income_exp_data %>%
  
  mutate(
    
    # Group three waves into one panel year
    PANEL_YEAR = case_when(
      WAVE_NO %in% c(25, 26, 27) ~ 2022,
      WAVE_NO %in% c(28, 29, 30) ~ 2023,
      WAVE_NO %in% c(31, 32, 33) ~ 2024,
      WAVE_NO %in% c(34, 35, 36) ~ 2025,
      TRUE ~ NA_real_
    ),
    
    # Keep the three agricultural categories separately.
    # Treat all remaining non-missing occupation groups as non-agricultural.
    PLOT_GROUP = case_when(
      OCCUPATION_GROUP == "Agricultural Labourers" ~
        "Agricultural Labourers",
      
      OCCUPATION_GROUP == "Organised Farmers" ~
        "Organised Farmers",
      
      OCCUPATION_GROUP == "Small/Marginal Farmers" ~
        "Small/Marginal Farmers",
      
      !is.na(OCCUPATION_GROUP) ~
        "Non-agricultural Households",
      
      TRUE ~ NA_character_
    )
  ) %>%
  
  filter(
    !is.na(PANEL_YEAR),
    !is.na(PLOT_GROUP),
    !is.na(FINAL_HH_WEIGHT),
    FINAL_HH_WEIGHT > 0
  ) %>%
  
  group_by(
    HH_ID,
    PANEL_YEAR,
    PLOT_GROUP
  ) %>%
  
  summarise(
    
    # Number of distinct waves observed in the household-year
    n_waves = n_distinct(WAVE_NO),
    
    # Mean household weight across the three waves
    hh_weight = mean(
      FINAL_HH_WEIGHT,
      na.rm = TRUE
    ),
    
    # Mean monthly per-capita deflated expenditure
    mean_exp = mean(
      PER_CAPITA_DEFLATED_EXP,
      na.rm = TRUE
    ),
    
    # Income coefficient of variation
    cv_inc =
      sd(PER_CAPITA_DEFLATED_INC, na.rm = TRUE) /
      mean(PER_CAPITA_DEFLATED_INC, na.rm = TRUE),
    
    # Expenditure coefficient of variation
    cv_exp =
      sd(PER_CAPITA_DEFLATED_EXP, na.rm = TRUE) /
      mean(PER_CAPITA_DEFLATED_EXP, na.rm = TRUE),
    
    .groups = "drop"
  ) %>%
  
  filter(
    n_waves == 3,
    mean_exp > 0,
    hh_weight > 0,
    is.finite(cv_inc),
    is.finite(cv_exp)
  ) %>%
  
  mutate(
    
    log_mean_exp = log(mean_exp),
    
    # Fix the legend order
    PLOT_GROUP = factor(
      PLOT_GROUP,
      levels = c(
        "Agricultural Labourers",
        "Organised Farmers",
        "Small/Marginal Farmers",
        "Non-agricultural Households"
      )
    )
  )


# ------------------------------------------------------------------------------
# 2. Convert income CV and expenditure CV into long format for faceting
# ------------------------------------------------------------------------------

faceted_cv_plot_data_long <- faceted_cv_plot_data %>%
  
  pivot_longer(
    cols = c(cv_inc, cv_exp),
    names_to = "OUTCOME",
    values_to = "CV"
  ) %>%
  
  mutate(
    OUTCOME = recode(
      OUTCOME,
      cv_inc = "Income CV",
      cv_exp = "Expenditure CV"
    ),
    
    OUTCOME = factor(
      OUTCOME,
      levels = c(
        "Income CV",
        "Expenditure CV"
      )
    )
  )


# ------------------------------------------------------------------------------
# 3. Agricultural observations used for the scatter points
#
# Non-agricultural households are excluded from this object because the requested
# addition is a non-agricultural regression line, not non-agricultural points.
# ------------------------------------------------------------------------------

agricultural_points_data <- faceted_cv_plot_data_long %>%
  filter(
    PLOT_GROUP != "Non-agricultural Households"
  )


# ------------------------------------------------------------------------------
# 4. Define x-axis breaks and labels
# ------------------------------------------------------------------------------

x_breaks <- seq(7, 10, by = 0.5)

x_labels <- comma(
  round(exp(x_breaks), 0)
)


# ------------------------------------------------------------------------------
# 5. Create the stacked faceted plot
# ------------------------------------------------------------------------------

faceted_cv_plot <- ggplot(
  faceted_cv_plot_data_long,
  aes(
    x = log_mean_exp,
    y = CV,
    color = PLOT_GROUP
  )
) +
  
  # Jittered points for the three agricultural categories only
  geom_jitter(
    data = agricultural_points_data,
    width = 0.04,
    height = 0.03,
    alpha = 0.18,
    size = 1
  ) +
  
  # Weighted linear fitted lines for all four groups
  geom_smooth(
    aes(weight = hh_weight),
    method = "lm",
    se = FALSE,
    linewidth = 1
  ) +
  
  # Stacked facets
  facet_wrap(
    ~ OUTCOME,
    nrow = 2
  ) +
  
  # Preserve the original agricultural colors;
  # use black for the non-agricultural line
  scale_color_manual(
    values = c(
      "Agricultural Labourers" = "#F8766D",
      "Organised Farmers" = "#00BA38",
      "Small/Marginal Farmers" = "#619CFF",
      "Non-agricultural Households" = "black"
    ),
    drop = FALSE
  ) +
  
  # Show real expenditure values on the x-axis
  scale_x_continuous(
    breaks = x_breaks,
    labels = x_labels
  ) +
  
  coord_cartesian(
    xlim = c(7, 10),
    ylim = c(0, 1.5)
  ) +
  
  labs(
    x = "Mean monthly per-capita expenditure (log scale)",
    y = "Coefficient of variation",
    color = "Occupation group"
  ) +
  
  theme_minimal() +
  
  theme(
    plot.subtitle = element_text(
      hjust = 0.5
    ),
    
    legend.position = "bottom",
    
    legend.title = element_text(
      face = "bold"
    ),
    
    strip.text = element_text(
      face = "bold",
      size = 11
    ),
    
    panel.border = element_rect(
      colour = "darkgrey",
      fill = NA,
      linewidth = 0.8
    )
  )


# ------------------------------------------------------------------------------
# 6. Display and save
# ------------------------------------------------------------------------------

print(faceted_cv_plot)

ggsave(
  filename = "25Oct_income_and_expenditure_CV_faceted_with_nonag_line.png",
  plot = faceted_cv_plot,
  width = 8,
  height = 9,
  dpi = 300
)



##################################################################################################################################
#                                                                                                                                #
#      2.3 Figure 2: Fraction of the year in poverty by occupation group, raw points and smoothers (from final_timecount.R)      #
#                                                                                                                                #
##################################################################################################################################

#################################################
#                                               #
#   HYBRID:                                     #
#   TIME SPENT IN WORLD BANK POVERTY            #
#   Four household occupation groups            #
#   Income panel above expenditure panel        #
#                                               #
#################################################


# ------------------------------------------------
# 1. Create household-year analysis base
# ------------------------------------------------

timecount_four_group_base <- filtered_income_exp_data %>%
  
  mutate(
    
    # Combine three waves into one panel year
    PANEL_YEAR = case_when(
      WAVE_NO %in% c(25, 26, 27) ~ 2022,
      WAVE_NO %in% c(28, 29, 30) ~ 2023,
      WAVE_NO %in% c(31, 32, 33) ~ 2024,
      WAVE_NO %in% c(34, 35, 36) ~ 2025,
      TRUE ~ NA_real_
    ),
    
    # Four mutually exclusive occupation groups
    HOUSEHOLD_TYPE = case_when(
      
      OCCUPATION_GROUP == "Agricultural Labourers" ~
        "Agricultural Labourers",
      
      OCCUPATION_GROUP == "Organised Farmers" ~
        "Organised Farmers",
      
      OCCUPATION_GROUP == "Small/Marginal Farmers" ~
        "Small/Marginal Farmers",
      
      !is.na(OCCUPATION_GROUP) ~
        "Non-agricultural HH",
      
      TRUE ~ NA_character_
    )
    
  ) %>%
  
  filter(
    !is.na(HH_ID),
    !is.na(PANEL_YEAR),
    !is.na(HOUSEHOLD_TYPE),
    !is.na(WAVE_NO),
    
    !is.na(PER_CAPITA_DEFLATED_INC),
    !is.na(PER_CAPITA_DEFLATED_EXP),
    
    !is.na(POOR_INCOME),
    !is.na(POOR_EXPENDITURE),
    !is.na(POVERTY_LINE_MONTHLY),
    
    !is.na(FINAL_HH_WEIGHT),
    
    PER_CAPITA_DEFLATED_INC > 0,
    PER_CAPITA_DEFLATED_EXP > 0,
    POVERTY_LINE_MONTHLY > 0,
    FINAL_HH_WEIGHT > 0
  ) %>%
  
  # Retain balanced household-years with exactly three waves,
  # all three in the same occupation group (same rule as Figure 1 and the CV numbers).
  # Previously grouped by HH_ID and PANEL_YEAR only, which split households that changed
  # group during the year into 1- and 2-wave pieces.
  group_by(HH_ID, PANEL_YEAR, HOUSEHOLD_TYPE) %>%
  filter(n_distinct(WAVE_NO) == 3) %>%
  ungroup()


# ------------------------------------------------
# 2. Collapse to household-year level
# ------------------------------------------------

timecount_four_group_hhyear <- timecount_four_group_base %>%
  
  group_by(
    HH_ID,
    PANEL_YEAR,
    HOUSEHOLD_TYPE
  ) %>%
  
  summarise(
    
    FINAL_HH_WEIGHT = first(FINAL_HH_WEIGHT),
    
    # Mean monthly per-capita income and expenditure
    annual_pc_inc = mean(
      PER_CAPITA_DEFLATED_INC,
      na.rm = TRUE
    ),
    
    annual_pc_exp = mean(
      PER_CAPITA_DEFLATED_EXP,
      na.rm = TRUE
    ),
    
    # Fraction of the three observed months below
    # the dynamic World Bank poverty line
    timecount_inc = mean(
      POOR_INCOME,
      na.rm = TRUE
    ),
    
    timecount_exp = mean(
      POOR_EXPENDITURE,
      na.rm = TRUE
    ),
    
    .groups = "drop"
  )


# ------------------------------------------------
# 3. World Bank reference line for display
# ------------------------------------------------

# The actual monthly poverty classification remains dynamic:
# $3.00 per person per day × 2021 PPP conversion ×
# the number of days in each month.
#
# Because the graph requires one vertical reference line,
# use the mean of the distinct monthly World Bank thresholds
# represented in the analytical sample.

world_bank_plot_line <- timecount_four_group_base %>%
  
  distinct(
    MONTH_DATE,
    POVERTY_LINE_MONTHLY
  ) %>%
  
  summarise(
    mean_line = mean(
      POVERTY_LINE_MONTHLY,
      na.rm = TRUE
    )
  ) %>%
  
  pull(mean_line)

log_world_bank_plot_line <- log(world_bank_plot_line)


# ------------------------------------------------
# 4. Convert to long plotting data
# ------------------------------------------------

timecount_four_group_plot_data <- bind_rows(
  
  # Income panel
  timecount_four_group_hhyear %>%
    transmute(
      HH_ID,
      PANEL_YEAR,
      HOUSEHOLD_TYPE,
      FINAL_HH_WEIGHT,
      measure = "Income",
      log_x_value = log(annual_pc_inc),
      timecount = timecount_inc
    ),
  
  # Expenditure panel
  timecount_four_group_hhyear %>%
    transmute(
      HH_ID,
      PANEL_YEAR,
      HOUSEHOLD_TYPE,
      FINAL_HH_WEIGHT,
      measure = "Expenditure",
      log_x_value = log(annual_pc_exp),
      timecount = timecount_exp
    )
  
) %>%
  
  mutate(
    
    measure = factor(
      measure,
      levels = c(
        "Income",
        "Expenditure"
      )
    ),
    
    HOUSEHOLD_TYPE = factor(
      HOUSEHOLD_TYPE,
      levels = c(
        "Non-agricultural HH",
        "Agricultural Labourers",
        "Organised Farmers",
        "Small/Marginal Farmers"
      )
    )
  )


# ------------------------------------------------
# 5. Create figure (paper Figure 2): raw household-year points (jittered) with the smoothed lines.
# Each household-year is poor in 0, 1, 2 or 3 of its waves, so the points sit in four bands
# (0, 1/3, 2/3, 1); the smoothed lines are the weighted average share across households
# at each spending level.
# ------------------------------------------------

plot_timecount_four_groups <- ggplot(
  
  timecount_four_group_plot_data %>%
    filter(
      log_x_value >= 7.25,
      log_x_value <= 9.75
    ),
  
  aes(
    x = log_x_value,
    y = timecount,
    color = HOUSEHOLD_TYPE
  )
  
) +
  
  geom_point(
    alpha = 0.05,
    size = 0.4,
    position = position_jitter(width = 0, height = 0.015, seed = 1)
  ) +
  
  geom_smooth(
    aes(weight = FINAL_HH_WEIGHT),
    method = "loess",
    span = 0.25,
    se = FALSE,
    linewidth = 0.9
  ) +
  
  geom_vline(
    xintercept = log_world_bank_plot_line,
    linetype = "dashed",
    color = "black",
    linewidth = 0.7
  ) +
  
  facet_wrap(
    ~measure,
    nrow = 1
  ) +
  
  scale_x_continuous(
    limits = c(7, 10),
    breaks = seq(7, 10, 0.5),
    labels = function(x) {
      scales::comma(round(exp(x), 0))
    }
  ) +
  
  scale_y_continuous(
    breaks = c(0, 1/3, 2/3, 1),
    labels = c("0", "1/3", "2/3", "1")
  ) +
  
  labs(
    title = "Time Spent in Poverty Across Household Occupation Groups",
    x = "Average monthly per-capita income or expenditure over the year (rupees)",
    y = "Share of waves in poverty",
    color = "Household occupation group"
  ) +
  
  guides(color = guide_legend(nrow = 1, override.aes = list(alpha = 1, size = 2))) +
  
  theme_minimal() +
  
  theme(
    legend.position = "bottom",
    plot.title = element_text(hjust = 0.5),
    strip.text = element_text(face = "plain")
  )

print(plot_timecount_four_groups)

ggsave(
  filename = paste0(
    format(Sys.Date(), "%Y%m%d"),
    "_timecount_world_bank_four_groups.png"
  ),
  plot = plot_timecount_four_groups,
  width = 14,
  height = 6,
  dpi = 600
)


# ------------------------------------------------
# 7. Display reference-line value
# ------------------------------------------------

cat(
  "Mean monthly World Bank poverty line shown in figure:",
  round(world_bank_plot_line, 2),
  "June 2021 INR per person per month\n"
)

cat(
  "Logged World Bank poverty line shown in figure:",
  round(log_world_bank_plot_line, 3),
  "\n"
)



##################################################################################################################################
#                                                                                                                                #
#                                           2.4 Settings used by Table 2 (section 2.6)                                           #
#                                                                                                                                #
##################################################################################################################################

# The old Figure 4 code (teal three-panel worst-wave figure) was removed; the paper now uses Josh's Figure 4 (section 2.4b).
# These three settings are kept because Table 2 (2.6) uses them.

Z_USD_PER_DAY = 3.00                    # World Bank line, 2021 PPP $ per person per day
PPP_INR_PER_USD_2021 = 19.46895027
FGT_ALPHA = 2                           # 2 = squared poverty gap (severity); 1 = poverty gap



##################################################################################################################################
#                                                                                                                                #
#                          2.4b Figure 3 (Josh): worst and best wave vs. household-year average, hexbin                          #
#                                                                                                                                #
##################################################################################################################################

# Josh's code, copied unchanged from final_R_scripts/Josh_figure4.R; only data_path was updated to the replication path.

# Figure 4: worst and best wave vs. household-year average, for annually poor
# households. Panels show expenditure, the Watts index, and FGT (alpha = 2).
#
# Run from the folder containing the data file:
#   Rscript figure4.R [output_path]

library(data.table)
library(ggplot2)
library(patchwork)

data_path <- file.path(BASE_DIR, "filtered_income_exp_data.rds")
args <- commandArgs(trailingOnly = TRUE)
output_path <- if (length(args) > 0) args[1] else "figure4.png"

ppp_rate <- 19.47                # rupees per 2021 PPP dollar
z <- 3 * ppp_rate                # poverty line: rupees per person per day

point_colour <- "#00BFC4"
point_alpha <- 0.2
point_size_range <- c(0.2, 2.8)

extend_exp_panel <- TRUE         # TRUE: equal axes in panel 1, adding the worst
                                 # and best waves of households averaging above $3

plot_style <- "hexbin"           # "hexbin" or "points" (the published scatter)
hex_bins <- 45
hex_colours_worst <- c("#FBE4D6", "#D9622B", "#5E2006")
hex_colours_best <- c("#D9F3F4", "#00A3A8", "#00363A")
hex_limits <- c(0.001, 100)      # shared log color scale, % per hexagon

# Data -------------------------------------------------------------------------

waves <- as.data.table(readRDS(data_path))[, .(
  HH_ID,
  YEAR,
  expenditure = PER_CAPITA_DEFLATED_EXP / as.numeric(DAYS_IN_MONTH),
  survey_weight = R_HH_WGT_FOR_COUNTRY_MS,
  HH_SIZE
)]

# Keep household-years with all three waves (2022-24, anchor months only).
waves[, n_waves := .N, by = .(HH_ID, YEAR)]
waves <- waves[n_waves == 3]

household_years <- waves[, .(
  average = mean(expenditure),
  worst = min(expenditure),
  best = max(expenditure),
  weight = mean(survey_weight) * mean(HH_SIZE)
), by = .(HH_ID, YEAR)]

# Annually poor: mean daily expenditure below the line. All three panels use
# this sample. Watts and FGT are computed on the average, worst-wave, and
# best-wave values, and are zero at or above the line (Eqs. 4-5).
poor <- household_years[average < z]

watts <- function(x) fifelse(x < z, log(z / x), 0)
fgt2 <- function(x) fifelse(x < z, ((z - x) / z)^2, 0)

poor[, `:=`(
  exp_average = average / ppp_rate,
  exp_worst = worst / ppp_rate,
  exp_best = best / ppp_rate,
  watts_average = watts(average),
  watts_worst = watts(worst),
  watts_best = watts(best),
  fgt2_average = fgt2(average),
  fgt2_worst = fgt2(worst),
  fgt2_best = fgt2(best)
)]

# Better-off households for the extended panel 1: average above the line, up to
# the highest best wave among the annually poor (the top of the axis). Their best
# waves can exceed the axis; those fall outside the window and are not plotted.
exp_axis_max <- poor[, max(exp_best)]
better_off <- household_years[average >= z & average / ppp_rate <= exp_axis_max]
better_off[, `:=`(
  exp_average = average / ppp_rate,
  exp_worst = worst / ppp_rate,
  exp_best = best / ppp_rate
)]

if (extend_exp_panel) {
  cat("Better-off household-years added:", nrow(better_off), "\n")
  cat("  weighted share with worst wave under $3:",
      round(better_off[, weighted.mean(worst < z, weight)], 3), "\n")
  cat("  best wave beyond the axis:", better_off[exp_best > exp_axis_max, .N],
      "weighted share:",
      round(better_off[, weighted.mean(exp_best > exp_axis_max, weight)], 3), "\n")
  cat("Non-poor household-years beyond the axis:",
      household_years[average / ppp_rate > exp_axis_max, .N],
      "of which worst wave under $3:",
      household_years[average / ppp_rate > exp_axis_max & worst < z, .N], "\n")
}

# Share of household-years with no poverty in their best wave (labeled on the
# Watts and FGT panels).
zero_share <- poor[, weighted.mean(best >= z, weight)]
zero_label <- sprintf("%.0f%% of household-years:\nzero poverty in best wave", 100 * zero_share)

cat("Household-years plotted:", nrow(poor), "\n")
cat("Weighted share with zero poverty in best wave:", round(zero_share, 3), "\n")
print(poor[, .N, keyby = YEAR])

# Plot -------------------------------------------------------------------------

# Each household-year appears twice: its worst wave (above the dashed line) and
# its best wave (below it).
make_panel <- function(measure, title, reverse = FALSE) {
  plot_data <- rbindlist(lapply(c("worst", "best"), function(wave) {
    data.table(
      x = poor[[paste0(measure, "_average")]],
      y = poor[[paste0(measure, "_", wave)]],
      weight = poor$weight,
      wave = wave
    )
  }))

  if (reverse && extend_exp_panel) {
    plot_data <- rbind(
      plot_data,
      better_off[, .(x = exp_average, y = exp_worst, weight, wave = "worst")],
      better_off[exp_best <= exp_axis_max, .(x = exp_average, y = exp_best, weight, wave = "best")]
    )
  }

  # By default the expenditure panel lets y run past $3 because best waves can be
  # well above the line, while average spending cannot. Other panels share one range.
  equal_axes <- !reverse || extend_exp_panel
  x_limits <- if (equal_axes) range(plot_data$x, plot_data$y) else range(plot_data$x)
  y_limits <- if (equal_axes) x_limits else range(plot_data$y)

  # Pad by one hexagon so hexagons centered at the edge are not dropped.
  if (plot_style == "hexbin") {
    x_limits <- x_limits + c(-1, 1) * diff(x_limits) / hex_bins
    y_limits <- y_limits + c(-1, 1) * diff(y_limits) / hex_bins
  }

  # In the hexbin, color is each hexagon's share of the weighted household-years
  # for that wave type. Hexagons are the same size on screen across panels.
  hex_layer <- function(wave_type, colours, legend_title, legend_order) {
    list(
      geom_hex(
        data = plot_data[wave == wave_type],
        aes(weight = weight, fill = after_stat(density * 100)),
        bins = hex_bins
      ),
      scale_fill_gradientn(
        colours = colours,
        transform = "log10",
        limits = hex_limits,
        oob = scales::squish,
        labels = as.character,
        name = legend_title,
        guide = guide_colourbar(order = legend_order)
      )
    )
  }

  marks <- if (plot_style == "hexbin") {
    list(
      hex_layer("worst", hex_colours_worst, "Worst wave\n% of household-years\nper hexagon", 1),
      ggnewscale::new_scale_fill(),
      hex_layer("best", hex_colours_best, "Best wave\n% of household-years\nper hexagon", 2)
    )
  } else {
    list(
      geom_point(aes(size = weight), colour = point_colour, alpha = point_alpha, stroke = 0),
      scale_size(range = point_size_range, guide = "none")
    )
  }

  panel <- ggplot(plot_data, aes(x, y, group = wave)) +
    marks +
    geom_abline(slope = 1, intercept = 0, linetype = "dashed", linewidth = 0.6) +
    labs(title = title, x = NULL, y = NULL) +
    theme_bw(base_size = 11) +
    theme(
      plot.title = element_text(face = "bold", size = 12, hjust = 0.5),
      axis.title = element_text(size = 11),
      axis.text = element_text(size = 9.5),
      axis.ticks = element_blank(),
      aspect.ratio = 1,
      panel.border = element_rect(colour = "grey60", fill = NA),
      plot.margin = margin(2, 4, 2, 4)
    )

  if (reverse) {
    # In the extended panel, solid lines mark the $3 poverty line on each axis.
    poverty_lines <- if (extend_exp_panel) {
      list(
        geom_hline(yintercept = 3, colour = "grey30", linewidth = 0.4),
        geom_vline(xintercept = 3, colour = "grey30", linewidth = 0.4)
      )
    }

    panel +
      poverty_lines +
      scale_x_reverse(limits = rev(x_limits), breaks = seq_len(floor(max(x_limits)))) +
      scale_y_reverse(limits = rev(y_limits), breaks = seq_len(floor(max(y_limits))))
  } else {
    panel +
      scale_x_continuous(limits = x_limits, labels = as.character) +
      scale_y_continuous(limits = y_limits, labels = as.character) +
      annotate(
        "text",
        x = x_limits[2] - 0.03 * diff(x_limits),
        y = 0.05 * diff(y_limits),
        label = zero_label,
        hjust = 1,
        vjust = 0,
        size = 3.2,
        colour = "grey20"
      )
  }
}

panel_exp <- make_panel(
  "exp",
  "Expenditure per person per day\n(2021 PPP $)",
  reverse = TRUE
) + labs(y = "Worst wave (above line) and best wave (below line)")

panel_watts <- make_panel(
  "watts",
  "Watts index, ln(z / expenditure)"
) + labs(x = "Average over the household-year")

panel_fgt2 <- make_panel(
  "fgt2",
  "FGT (alpha = 2), ((z - expenditure) / z)^2"
)

figure4 <- panel_exp + panel_watts + panel_fgt2 +
  plot_layout(nrow = 1, guides = "collect")

ggsave(output_path, figure4, width = 13.5, height = 4.8, dpi = 300, bg = "white")
cat("Saved:", output_path, "\n")



##################################################################################################################################
#                                                                                                                                #
#                              2.5 Table 1 and SI Table S6 (relative line): Poverty exposure, 2024                               #
#                         Change: added "Average poor" / "Average non-poor" subheading rows with totals                          #
#                                                                                                                                #
##################################################################################################################################

###############################################################
#                                                             #
#   POVERTY EXPOSURE TABLES, 2024                             #
#                                                             #
#   Version 1: World Bank $3/day poverty line                 #
#   Version 2: 60% weighted-median relative poverty lines     #
#                                                             #
###############################################################


# -----------------------------------------------------------
# SHARE OF THE POPULATION
# -----------------------------------------------------------
#
# Formula:
#
#   Sum of household weights for households in the category
#   ---------------------------------------------------------
#   Sum of household weights for all households in the group
#
# Example:
# Share of agricultural households that are sometimes poor =
#
#   Weighted number of agricultural households sometimes poor
#   ----------------------------------------------------------
#   Weighted number of all agricultural households
#
# Multiply by 100 to report as a percentage.

# -----------------------------------------------------------
# SHARE OF POOR WAVES
# -----------------------------------------------------------
#
# Formula:
#
#   Sum of weights for poor waves contributed by the category
#   ---------------------------------------------------------
#   Sum of weights for all poor waves in the group
#
# Example:
# Poor-wave share contributed by households that are
# "not poor annually, but sometimes poor" =
#
#   Weighted poor waves from those households
#   ------------------------------------------
#   Weighted poor waves from all households
#
# Multiply by 100 to report as a percentage.
# 
# -----------------------------------------------------------
# Weights: 
# -----------------------------------------------------------
# 
# For household-level population shares and the relative poverty-line 
# calculation, we use each household’s average 2024 person weight, calculated 
# as the mean of R_HH_WGT_FOR_COUNTRY_MS × HH_SIZE across the three waves; 
# for poor-wave shares, we use the wave-specific person weight for each 
# individual wave rather than the averaged household weight. 
# The old FINAL_HH_WEIGHT is not used in this table.

# =============================================================
# 1. Settings
# =============================================================

today_stamp <- format(Sys.Date(), "%Y%m%d")

agricultural_occupations <- c(
  "Agricultural Labourers",
  "Organised Farmers",
  "Small/Marginal Farmers"
)

group_levels <- c(
  "All households",
  "Agricultural",
  "Non-Agricultural"
)

measure_levels <- c(
  "Income",
  "Expenditure"
)

# Subheading rows ("Average poor" / "Average non-poor") show the total
# of the two rows listed under them
category_levels <- c(
  "Average poor",
  "Always poor",
  "Poor annually, but sometimes not poor",
  "Average non-poor",
  "Not poor annually, but sometimes poor",
  "Never Poor"
)


# =============================================================
# 2. Check required variables
# =============================================================

required_variables <- c(
  "HH_ID",
  "WAVE_NO",
  "OCCUPATION_GROUP",
  "PER_CAPITA_DEFLATED_INC",
  "PER_CAPITA_DEFLATED_EXP",
  "R_HH_WGT_FOR_COUNTRY_MS",
  "HH_SIZE",
  "POVERTY_LINE_MONTHLY"
)

missing_variables <- setdiff(
  required_variables,
  names(filtered_income_exp_data)
)

if (length(missing_variables) > 0) {
  stop(
    paste(
      "The following required variables are missing:",
      paste(missing_variables, collapse = ", ")
    )
  )
}


# =============================================================
# 3. Construct common 2024 base data
# =============================================================

poverty_2024_base <- filtered_income_exp_data %>%
  
  filter(
    WAVE_NO %in% c(31, 32, 33),
    !is.na(HH_ID),
    !is.na(WAVE_NO),
    !is.na(OCCUPATION_GROUP),
    !is.na(PER_CAPITA_DEFLATED_INC),
    !is.na(PER_CAPITA_DEFLATED_EXP),
    !is.na(R_HH_WGT_FOR_COUNTRY_MS),
    R_HH_WGT_FOR_COUNTRY_MS > 0,
    !is.na(HH_SIZE),
    HH_SIZE > 0
  ) %>%
  
  mutate(
    
    PANEL_YEAR = 2024,
    
    # Josh's logic: each wave uses its own person weight,
    # equal to the wave-specific household weight multiplied by household size.
    WAVE_PERSON_WEIGHT = R_HH_WGT_FOR_COUNTRY_MS * HH_SIZE,
    
    AGRI_GROUP = case_when(
      OCCUPATION_GROUP %in% agricultural_occupations ~
        "Agricultural",
      
      !is.na(OCCUPATION_GROUP) ~
        "Non-Agricultural",
      
      TRUE ~ NA_character_
    )
  ) %>%
  
  group_by(HH_ID) %>%
  
  mutate(
    n_waves = n_distinct(WAVE_NO)
  ) %>%
  
  ungroup() %>%
  
  filter(
    n_waves == 3,
    !is.na(AGRI_GROUP)
  )


# =============================================================
# 4. Function that creates one poverty-exposure table
# =============================================================

create_poverty_exposure_table <- function(
    data,
    poverty_definition = c("world_bank", "relative_60")
) {
  
  poverty_definition <- match.arg(poverty_definition)
  
  
  # -----------------------------------------------------------
  # 4a. Household-year resources
  # -----------------------------------------------------------
  
  annual_hh <- data %>%
    
    group_by(HH_ID) %>%
    
    summarise(
      
      AGRI_GROUP = first(AGRI_GROUP),
      
      hh_weight = mean(
        WAVE_PERSON_WEIGHT,
        na.rm = TRUE
      ),
      
      annual_inc = mean(
        PER_CAPITA_DEFLATED_INC,
        na.rm = TRUE
      ),
      
      annual_exp = mean(
        PER_CAPITA_DEFLATED_EXP,
        na.rm = TRUE
      ),
      
      annual_wb_line = mean(
        POVERTY_LINE_MONTHLY,
        na.rm = TRUE
      ),
      
      .groups = "drop"
    )
  
  
  # -----------------------------------------------------------
  # 4b. Define poverty lines and poverty flags
  # -----------------------------------------------------------
  
  if (poverty_definition == "world_bank") {
    
    # Require the monthly World Bank poverty line
    scored_waves <- data %>%
      
      filter(
        !is.na(POVERTY_LINE_MONTHLY)
      ) %>%
      
      mutate(
        poor_inc =
          PER_CAPITA_DEFLATED_INC < POVERTY_LINE_MONTHLY,
        
        poor_exp =
          PER_CAPITA_DEFLATED_EXP < POVERTY_LINE_MONTHLY
      )
    
    
    annual_hh <- annual_hh %>%
      
      filter(
        !is.na(annual_wb_line)
      ) %>%
      
      mutate(
        annual_poor_inc =
          annual_inc < annual_wb_line,
        
        annual_poor_exp =
          annual_exp < annual_wb_line
      )
    
    
    mean_annual_wb_line <- mean(
      annual_hh$annual_wb_line,
      na.rm = TRUE
    )
    
    
    poverty_lines <- tibble(
      definition = "World Bank $3/day",
      measure = c("Income", "Expenditure"),
      poverty_line = c(
        mean_annual_wb_line,
        mean_annual_wb_line
      )
    )
    
  } else {
    
    # ---------------------------------------------------------
    # Separate relative poverty lines
    #
    # Income line:
    # 60% of weighted median annual income
    #
    # Expenditure line:
    # 60% of weighted median annual expenditure
    # ---------------------------------------------------------
    
    relative_income_line <- 0.60 * as.numeric(
      Hmisc::wtd.quantile(
        x = annual_hh$annual_inc,
        weights = annual_hh$hh_weight,
        probs = 0.50,
        normwt = FALSE,
        na.rm = TRUE
      )
    )
    
    
    relative_expenditure_line <- 0.60 * as.numeric(
      Hmisc::wtd.quantile(
        x = annual_hh$annual_exp,
        weights = annual_hh$hh_weight,
        probs = 0.50,
        normwt = FALSE,
        na.rm = TRUE
      )
    )
    
    
    scored_waves <- data %>%
      
      mutate(
        poor_inc =
          PER_CAPITA_DEFLATED_INC < relative_income_line,
        
        poor_exp =
          PER_CAPITA_DEFLATED_EXP < relative_expenditure_line
      )
    
    
    annual_hh <- annual_hh %>%
      
      mutate(
        annual_poor_inc =
          annual_inc < relative_income_line,
        
        annual_poor_exp =
          annual_exp < relative_expenditure_line
      )
    
    
    poverty_lines <- tibble(
      definition = "60% weighted median",
      measure = c("Income", "Expenditure"),
      poverty_line = c(
        relative_income_line,
        relative_expenditure_line
      )
    )
  }
  
  
  # -----------------------------------------------------------
  # 4c. Household poverty exposure
  # -----------------------------------------------------------
  
  hh_exposure <- scored_waves %>%
    
    group_by(HH_ID) %>%
    
    summarise(
      
      AGRI_GROUP = first(AGRI_GROUP),
      
      hh_weight = mean(
        WAVE_PERSON_WEIGHT,
        na.rm = TRUE
      ),
      
      poor_months_inc = sum(
        poor_inc,
        na.rm = TRUE
      ),
      
      poor_months_exp = sum(
        poor_exp,
        na.rm = TRUE
      ),
      
      .groups = "drop"
    ) %>%
    
    left_join(
      annual_hh %>%
        select(
          HH_ID,
          annual_poor_inc,
          annual_poor_exp
        ),
      by = "HH_ID"
    )
  
  
  # -----------------------------------------------------------
  # 4d. Convert household data to long format
  # -----------------------------------------------------------
  
  hh_long <- bind_rows(
    
    hh_exposure %>%
      transmute(
        HH_ID,
        AGRI_GROUP,
        hh_weight,
        measure = "Income",
        poor_months = poor_months_inc,
        annual_poor = annual_poor_inc
      ),
    
    hh_exposure %>%
      transmute(
        HH_ID,
        AGRI_GROUP,
        hh_weight,
        measure = "Expenditure",
        poor_months = poor_months_exp,
        annual_poor = annual_poor_exp
      )
    
  ) %>%
    
    mutate(
      
      exposure_category = case_when(
        poor_months == 3 ~ "Always poor",
        poor_months %in% c(1, 2) ~ "Sometimes poor",
        poor_months == 0 ~ "Never Poor",
        TRUE ~ NA_character_
      ),
      
      annual_category = case_when(
        annual_poor == TRUE ~ "Average poor",       # was "Poor annually"
        annual_poor == FALSE ~ "Average non-poor",  # was "Not poor annually"
        TRUE ~ NA_character_
      ),
      
      crossover_category = case_when(
        
        annual_poor == FALSE &
          poor_months %in% c(1, 2) ~
          "Not poor annually, but sometimes poor",
        
        annual_poor == TRUE &
          poor_months %in% c(1, 2) ~
          "Poor annually, but sometimes not poor",
        
        TRUE ~ NA_character_
      )
    )
  
  
  # -----------------------------------------------------------
  # 4e. Create All, Agricultural and Non-Agricultural views
  # -----------------------------------------------------------
  
  hh_views <- bind_rows(
    
    hh_long %>%
      mutate(group = "All households"),
    
    hh_long %>%
      mutate(group = AGRI_GROUP)
    
  )
  
  
  # -----------------------------------------------------------
  # 4f. Population denominator
  # -----------------------------------------------------------
  
  population_denominator <- hh_views %>%
    
    group_by(group, measure) %>%
    
    summarise(
      total_population_weight = sum(
        hh_weight,
        na.rm = TRUE
      ),
      .groups = "drop"
    )
  
  
  # -----------------------------------------------------------
  # Helper: population share for any category variable
  # -----------------------------------------------------------
  
  calculate_population_share <- function(
    input_data,
    category_variable
  ) {
    
    input_data %>%
      
      filter(
        !is.na(.data[[category_variable]])
      ) %>%
      
      transmute(
        group,
        measure,
        category = .data[[category_variable]],
        hh_weight
      ) %>%
      
      group_by(group, measure, category) %>%
      
      summarise(
        category_population_weight = sum(
          hh_weight,
          na.rm = TRUE
        ),
        .groups = "drop"
      ) %>%
      
      left_join(
        population_denominator,
        by = c("group", "measure")
      ) %>%
      
      mutate(
        share_population =
          100 *
          category_population_weight /
          total_population_weight
      ) %>%
      
      select(
        group,
        measure,
        category,
        share_population
      )
  }
  
  
  population_exposure <- calculate_population_share(
    hh_views,
    "exposure_category"
  )
  
  population_annual <- calculate_population_share(
    hh_views,
    "annual_category"
  )
  
  population_crossover <- calculate_population_share(
    hh_views,
    "crossover_category"
  )
  
  
  population_shares <- bind_rows(
    population_exposure,
    population_annual,
    population_crossover
  )
  
  
  # -----------------------------------------------------------
  # 4g. Convert monthly observations to long format
  # -----------------------------------------------------------
  
  wave_long <- bind_rows(
    
    scored_waves %>%
      transmute(
        HH_ID,
        AGRI_GROUP,
        wave_weight = WAVE_PERSON_WEIGHT,
        measure = "Income",
        poor_wave = poor_inc
      ),
    
    scored_waves %>%
      transmute(
        HH_ID,
        AGRI_GROUP,
        wave_weight = WAVE_PERSON_WEIGHT,
        measure = "Expenditure",
        poor_wave = poor_exp
      )
    
  ) %>%
    
    left_join(
      hh_long %>%
        select(
          HH_ID,
          measure,
          exposure_category,
          annual_category,
          crossover_category
        ),
      by = c("HH_ID", "measure")
    )
  
  
  wave_views <- bind_rows(
    
    wave_long %>%
      mutate(group = "All households"),
    
    wave_long %>%
      mutate(group = AGRI_GROUP)
    
  )
  
  
  # -----------------------------------------------------------
  # 4h. Correct poor-wave denominator
  #
  # Denominator = all weighted poor waves within each
  # group and poverty measure.
  # -----------------------------------------------------------
  
  poor_wave_denominator <- wave_views %>%
    
    filter(
      poor_wave == TRUE
    ) %>%
    
    group_by(group, measure) %>%
    
    summarise(
      total_poor_wave_weight = sum(
        wave_weight,
        na.rm = TRUE
      ),
      .groups = "drop"
    )
  
  
  # -----------------------------------------------------------
  # Helper: poor-wave share for any category variable
  # -----------------------------------------------------------
  
  calculate_poor_wave_share <- function(
    input_data,
    category_variable
  ) {
    
    input_data %>%
      
      filter(
        poor_wave == TRUE,
        !is.na(.data[[category_variable]])
      ) %>%
      
      transmute(
        group,
        measure,
        category = .data[[category_variable]],
        wave_weight
      ) %>%
      
      group_by(group, measure, category) %>%
      
      summarise(
        category_poor_wave_weight = sum(
          wave_weight,
          na.rm = TRUE
        ),
        .groups = "drop"
      ) %>%
      
      left_join(
        poor_wave_denominator,
        by = c("group", "measure")
      ) %>%
      
      mutate(
        share_poor_waves = if_else(
          total_poor_wave_weight > 0,
          100 *
            category_poor_wave_weight /
            total_poor_wave_weight,
          0
        )
      ) %>%
      
      select(
        group,
        measure,
        category,
        share_poor_waves
      )
  }
  
  
  poor_wave_exposure <- calculate_poor_wave_share(
    wave_views,
    "exposure_category"
  )
  
  poor_wave_annual <- calculate_poor_wave_share(
    wave_views,
    "annual_category"
  )
  
  poor_wave_crossover <- calculate_poor_wave_share(
    wave_views,
    "crossover_category"
  )
  
  
  poor_wave_shares <- bind_rows(
    poor_wave_exposure,
    poor_wave_annual,
    poor_wave_crossover
  )
  
  
  # -----------------------------------------------------------
  # 4i. Combine population and poor-wave shares
  # -----------------------------------------------------------
  
  all_combinations <- expand_grid(
    group = group_levels,
    measure = measure_levels,
    category = category_levels
  )
  
  
  final_table_unrounded <- all_combinations %>%
    
    left_join(
      population_shares,
      by = c(
        "group",
        "measure",
        "category"
      )
    ) %>%
    
    left_join(
      poor_wave_shares,
      by = c(
        "group",
        "measure",
        "category"
      )
    ) %>%
    
    mutate(
      share_population = replace_na(
        share_population,
        0
      ),
      
      share_poor_waves = replace_na(
        share_poor_waves,
        0
      )
    )
  
  
  # -----------------------------------------------------------
  # 4j. Diagnostic check
  #
  # The four mutually exclusive categories should add to 100%
  # for both the population share and the poor-wave share.
  # -----------------------------------------------------------
  
  diagnostic_check <- final_table_unrounded %>%
    
    filter(!category %in% c("Average poor", "Average non-poor")) %>%  # subtotals excluded so the four rows add to 100
    
    group_by(group, measure) %>%
    
    summarise(
      population_share_total =
        sum(share_population),
      
      poor_wave_share_total =
        sum(share_poor_waves),
      
      .groups = "drop"
    ) %>%
    
    mutate(
      population_difference_from_100 =
        population_share_total - 100,
      
      poor_wave_difference_from_100 =
        poor_wave_share_total - 100
    )
  
  
  # -----------------------------------------------------------
  # 4k. Final long table
  # -----------------------------------------------------------
  
  final_long_table <- final_table_unrounded %>%
    
    mutate(
      group = factor(
        group,
        levels = group_levels
      ),
      
      measure = factor(
        measure,
        levels = measure_levels
      ),
      
      category = factor(
        category,
        levels = category_levels
      )
    ) %>%
    
    arrange(
      measure,
      category,
      group
    ) %>%
    
    mutate(
      share_population = round(
        share_population,
        1
      ),
      
      share_poor_waves = round(
        share_poor_waves,
        1
      )
    )
  
  
  # -----------------------------------------------------------
  # 4l. Wide table matching the six-column structure
  # -----------------------------------------------------------
  
  final_wide_table <- final_long_table %>%
    
    mutate(
      group_key = recode(
        as.character(group),
        "All households" = "all",
        "Agricultural" = "agri",
        "Non-Agricultural" = "nonag"
      )
    ) %>%
    
    select(
      measure,
      category,
      group_key,
      share_population,
      share_poor_waves
    ) %>%
    
    pivot_wider(
      names_from = group_key,
      values_from = c(
        share_population,
        share_poor_waves
      ),
      names_glue = "{group_key}_{.value}"
    ) %>%
    
    select(
      measure,
      category,
      
      all_share_population,
      all_share_poor_waves,
      
      agri_share_population,
      agri_share_poor_waves,
      
      nonag_share_population,
      nonag_share_poor_waves
    ) %>%
    
    rename(
      `Poverty measure` = measure,
      `Category` = category,
      
      `All households: Share of population (%)` =
        all_share_population,
      
      `All households: Share of poor waves (%)` =
        all_share_poor_waves,
      
      `Agricultural: Share of population (%)` =
        agri_share_population,
      
      `Agricultural: Share of poor waves (%)` =
        agri_share_poor_waves,
      
      `Non-Agricultural: Share of population (%)` =
        nonag_share_population,
      
      `Non-Agricultural: Share of poor waves (%)` =
        nonag_share_poor_waves
    )
  
  
  return(
    list(
      long_table = final_long_table,
      wide_table = final_wide_table,
      poverty_lines = poverty_lines,
      diagnostic_check = diagnostic_check
    )
  )
}


# =============================================================
# 5. Create World Bank $3 poverty-line table
# =============================================================

wb_results <- create_poverty_exposure_table(
  data = poverty_2024_base,
  poverty_definition = "world_bank"
)


# =============================================================
# 6. Create 60% weighted-median poverty-line table
# =============================================================

relative_60_results <- create_poverty_exposure_table(
  data = poverty_2024_base,
  poverty_definition = "relative_60"
)


# =============================================================
# 7. Display results
# =============================================================

cat("\n============================================\n")
cat("WORLD BANK $3 POVERTY-LINE TABLE\n")
cat("============================================\n")

print(
  wb_results$wide_table,
  n = nrow(wb_results$wide_table)
)


cat("\n============================================\n")
cat("60% WEIGHTED-MEDIAN POVERTY-LINE TABLE\n")
cat("============================================\n")

print(
  relative_60_results$wide_table,
  n = nrow(relative_60_results$wide_table)
)


cat("\n============================================\n")
cat("POVERTY LINES USED\n")
cat("============================================\n")

print(wb_results$poverty_lines)
print(relative_60_results$poverty_lines)


cat("\n============================================\n")
cat("DENOMINATOR CHECKS\n")
cat("Difference should be approximately zero.\n")
cat("============================================\n")

print(wb_results$diagnostic_check)
print(relative_60_results$diagnostic_check)


# =============================================================
# 8. Export both versions in one workbook
# =============================================================

combined_output_file <- paste0(
  today_stamp,
  "_poverty_exposure_2024_both_definitions.xlsx"
)


write.xlsx(
  list(
    `World Bank $3` =
      wb_results$wide_table,
    
    `Relative 60 percent` =
      relative_60_results$wide_table,
    
    `All poverty lines` =
      bind_rows(
        wb_results$poverty_lines,
        relative_60_results$poverty_lines
      ),
    
    `WB diagnostic` =
      wb_results$diagnostic_check,
    
    `Relative diagnostic` =
      relative_60_results$diagnostic_check
  ),
  file = combined_output_file,
  overwrite = TRUE
)


cat("\nFile saved:\n")
cat(combined_output_file, "\n")



##################################################################################################################################
#                                                                                                                                #
#                2.6 Table 2, 2024: household-year average vs. worst wave vs. timecount (Headcount | Watts | FGT)                #
#                   Uses the settings from 2.4 (Z_USD_PER_DAY, PPP_INR_PER_USD_2021, FGT_ALPHA): run 2.4 first                   #
#                                                                                                                                #
##################################################################################################################################

# Three versions of each poverty measure, for each household-year (expenditure, $/person/day, 2021 PPP):
#   Average    : measure computed on the household-year average expenditure
#   Worst wave : measure computed on the lowest of the three waves
#   Best wave  : measure computed on the highest of the three waves
#   Time-count : measure computed in each wave, then averaged over the three waves
# Non-poor observations contribute 0 to Watts and FGT.
# All statistics weighted by the 2024 person weight (as in Table 1): mean of R_HH_WGT_FOR_COUNTRY_MS x HH_SIZE over the three 2024 waves.
# Columns: Full sample (all 2024 household-years) | Poor sample (2024 household-years poor on average).
# Restricted to 2024 to match Table 1.


#################################################
#                                               #
#    Step 1: Wave-level poverty measures        #
#                                               #
#################################################

hh_wave = filtered_income_exp_data %>%
  mutate(
    HH_YEAR = year(MONTH_DATE),
    DAILY_EXP_USD = PER_CAPITA_DEFLATED_EXP / days_in_month(MONTH_DATE) / PPP_INR_PER_USD_2021
  ) %>%
  group_by(HH_ID, HH_YEAR) %>%
  
  # 2024 only, to match Table 1
  filter(HH_YEAR == 2024) %>%
  
  # same household-years as Part E: all three waves, no zero / negative expenditure
  filter(n_distinct(WAVE_NO) == 3, n() == 3) %>%
  filter(all(DAILY_EXP_USD > 0)) %>%
  
  mutate(
    POOR_WAVE  = DAILY_EXP_USD < Z_USD_PER_DAY,
    WATTS_WAVE = ifelse(POOR_WAVE, log(Z_USD_PER_DAY / DAILY_EXP_USD), 0),
    FGT_WAVE   = ifelse(POOR_WAVE, ((Z_USD_PER_DAY - DAILY_EXP_USD) / Z_USD_PER_DAY)^FGT_ALPHA, 0)
  )

#################################################
#                                               #
#    Step 2: Household-year measures            #
#                                               #
#################################################

pov_measures_hhyear = hh_wave %>%
  summarise(
    AVG_EXP = mean(DAILY_EXP_USD),
    MIN_EXP = min(DAILY_EXP_USD),
    MAX_EXP = max(DAILY_EXP_USD),
    # number of waves in the household-year (always 3 here)
    N_WAVES = n(),
    # 2024 person weight, same as Table 1: mean over the three 2024 waves of
    # the wave-specific household weight x household size
    WEIGHT  = mean(R_HH_WGT_FOR_COUNTRY_MS * HH_SIZE),
    
    # time-count versions: average of the wave-level measures
    HC_TIMECOUNT    = mean(POOR_WAVE),
    WATTS_TIMECOUNT = mean(WATTS_WAVE),
    FGT_TIMECOUNT   = mean(FGT_WAVE),
    .groups = "drop"
  ) %>%
  mutate(
    POOR_ON_AVERAGE = AVG_EXP < Z_USD_PER_DAY,
    
    # average-based
    HC_AVG    = as.numeric(AVG_EXP < Z_USD_PER_DAY),
    WATTS_AVG = ifelse(AVG_EXP < Z_USD_PER_DAY, log(Z_USD_PER_DAY / AVG_EXP), 0),
    FGT_AVG   = ifelse(AVG_EXP < Z_USD_PER_DAY, ((Z_USD_PER_DAY - AVG_EXP) / Z_USD_PER_DAY)^FGT_ALPHA, 0),
    
    # worst-wave based
    HC_WORST    = as.numeric(MIN_EXP < Z_USD_PER_DAY),
    WATTS_WORST = ifelse(MIN_EXP < Z_USD_PER_DAY, log(Z_USD_PER_DAY / MIN_EXP), 0),
    FGT_WORST   = ifelse(MIN_EXP < Z_USD_PER_DAY, ((Z_USD_PER_DAY - MIN_EXP) / Z_USD_PER_DAY)^FGT_ALPHA, 0),
    
    # best-wave based
    HC_BEST    = as.numeric(MAX_EXP < Z_USD_PER_DAY),
    WATTS_BEST = ifelse(MAX_EXP < Z_USD_PER_DAY, log(Z_USD_PER_DAY / MAX_EXP), 0),
    FGT_BEST   = ifelse(MAX_EXP < Z_USD_PER_DAY, ((Z_USD_PER_DAY - MAX_EXP) / Z_USD_PER_DAY)^FGT_ALPHA, 0),

    # worst and best wave relative to the household-year average
    WORST_AS_SHARE_OF_AVG = MIN_EXP / AVG_EXP,
    BEST_AS_SHARE_OF_AVG  = MAX_EXP / AVG_EXP
  )

stopifnot(all(!is.na(pov_measures_hhyear$WEIGHT)), all(pov_measures_hhyear$WEIGHT > 0))

#################################################
#                                               #
#    Step 3: Summary table                      #
#                                               #
#################################################

summarise_pov_measures = function(df) {
  df %>%
    summarise(
      # 2024 only, so one household = one household-year
      `Household waves (N)` = sum(N_WAVES),
      `Households (N)`      = n_distinct(HH_ID),
      
      `Headcount: average`    = weighted.mean(HC_AVG, WEIGHT),
      `Headcount: worst wave` = weighted.mean(HC_WORST, WEIGHT),
      `Headcount: best wave`  = weighted.mean(HC_BEST, WEIGHT),
      `Headcount: timecount` = weighted.mean(HC_TIMECOUNT, WEIGHT),
      
      `Watts: average`    = weighted.mean(WATTS_AVG, WEIGHT),
      `Watts: worst wave` = weighted.mean(WATTS_WORST, WEIGHT),
      `Watts: best wave`  = weighted.mean(WATTS_BEST, WEIGHT),
      `Watts: timecount` = weighted.mean(WATTS_TIMECOUNT, WEIGHT),
      
      `FGT (alpha = 2): average`    = weighted.mean(FGT_AVG, WEIGHT),
      `FGT (alpha = 2): worst wave` = weighted.mean(FGT_WORST, WEIGHT),
      `FGT (alpha = 2): best wave`  = weighted.mean(FGT_BEST, WEIGHT),
      `FGT (alpha = 2): timecount` = weighted.mean(FGT_TIMECOUNT, WEIGHT),
      
      `Expenditure ($/day): household-year average` = weighted.mean(AVG_EXP, WEIGHT),
      `Expenditure ($/day): worst wave`             = weighted.mean(MIN_EXP, WEIGHT),
      `Expenditure ($/day): best wave`              = weighted.mean(MAX_EXP, WEIGHT),
      # Two versions of the worst/best-wave shares:
      # (a) ratio of averages, as used in the paper's Table 2: weighted mean of worst (best) wave / weighted mean of the average
      `Worst wave as share of average (ratio of averages, Table 2)` = weighted.mean(MIN_EXP, WEIGHT) / weighted.mean(AVG_EXP, WEIGHT),
      `Best wave as share of average (ratio of averages, Table 2)`  = weighted.mean(MAX_EXP, WEIGHT) / weighted.mean(AVG_EXP, WEIGHT),
      # (b) average of each household's own ratio
      `Worst wave as share of household-year average` = weighted.mean(WORST_AS_SHARE_OF_AVG, WEIGHT),
      `Best wave as share of household-year average`  = weighted.mean(BEST_AS_SHARE_OF_AVG, WEIGHT)
    ) %>%
    pivot_longer(everything(), names_to = "Statistic", values_to = "value")
}

pov_measures_table = summarise_pov_measures(pov_measures_hhyear) %>%
  rename(`Full sample` = value) %>%
  left_join(
    summarise_pov_measures(filter(pov_measures_hhyear, POOR_ON_AVERAGE)) %>%
      rename(`Poor sample` = value),
    by = "Statistic"
  ) %>%
  mutate(across(c(`Full sample`, `Poor sample`), ~ round(.x, 3)))

print(as.data.frame(pov_measures_table), right = FALSE)

write.xlsx(pov_measures_table, "worst_wave_poverty_measures_table.xlsx", overwrite = TRUE)






##################################################################################################################################
#                                                                                                                                #
#                               2.7 Figure 4 (Josh): Changes in poverty due to variance reduction                                #
#                                                                                                                                #
##################################################################################################################################

# Josh's code, copied unchanged from final_R_scripts/Josh_figure5.R; only data_path was updated to the replication path.

# Figure 5: change in poverty from mean-preserving reductions in within-year
# expenditure variance, following Eqs. 1 and 3-5 of the paper.
#
# Run from the folder containing the data file:
#   Rscript figure5.R [output_path]

library(data.table)
library(ggplot2)
library(patchwork)

data_path <- file.path(BASE_DIR, "filtered_income_exp_data.rds")
args <- commandArgs(trailingOnly = TRUE)
output_path <- if (length(args) > 0) args[1] else "figure5.png"

sample_years <- 2024             # same sample as Tables 1-2; use 2022:2024 to pool
variance_reductions <- seq(0, 1, by = 0.1)

ppp_rate <- 19.47                # rupees per 2021 PPP dollar
z <- 3 * ppp_rate                # poverty line: rupees per person per day

line_colours <- c(FGT2 = "#F8766D", Headcount = "#00BA38", Watts = "#619CFF")

# Data -------------------------------------------------------------------------

waves <- as.data.table(readRDS(data_path))[YEAR %in% sample_years, .(
  HH_ID,
  YEAR,
  expenditure = PER_CAPITA_DEFLATED_EXP / as.numeric(DAYS_IN_MONTH),
  survey_weight = R_HH_WGT_FOR_COUNTRY_MS,
  HH_SIZE
)]

# Keep household-years with all three waves (anchor months only).
waves[, n_waves := .N, by = .(HH_ID, YEAR)]
waves <- waves[n_waves == 3]

waves[, `:=`(
  mean_expenditure = mean(expenditure),
  weight = mean(survey_weight) * mean(HH_SIZE)
), by = .(HH_ID, YEAR)]

# Simulation -------------------------------------------------------------------

poverty_measures <- function(x, weight) {
  poor <- x < z
  c(
    Headcount = sum(weight * poor),
    Watts = sum(weight * poor * log(z / x)),
    FGT2 = sum(weight * poor * ((z - x) / z)^2)
  )
}

# Eq. 3 shrinks deviations from each household's mean by sqrt(1 - p).
# Each measure is the percent change from p = 0, so negative means poverty falls:
# 100 * (M(p) - M(0)) / M(0).
simulate_panel <- function(data, panel_name) {
  baseline <- poverty_measures(data$expenditure, data$weight)

  rbindlist(lapply(variance_reductions, function(p) {
    smoothed <- data$mean_expenditure +
      sqrt(1 - p) * (data$expenditure - data$mean_expenditure)
    measures <- poverty_measures(smoothed, data$weight)

    data.table(
      panel = panel_name,
      variance_reduction = round(100 * p),
      measure = names(measures),
      poverty_change = 100 * (measures / baseline - 1)
    )
  }))
}

results <- rbind(
  simulate_panel(waves, "A. All households"),
  simulate_panel(waves[mean_expenditure < z], "B. Annually poor"),
  simulate_panel(waves[mean_expenditure >= z], "C. Annually non-poor")
)

cat("Household-years:", uniqueN(waves, by = c("HH_ID", "YEAR")), "\n")
print(dcast(
  results[variance_reduction %in% c(10, 30, 100)],
  panel + measure ~ variance_reduction,
  value.var = "poverty_change"
), digits = 3)

# Numbers for citing in the text: percent change in poverty (negative means
# poverty falls) at each level of variance reduction.
numbers <- dcast(
  results[variance_reduction > 0],
  panel + measure ~ variance_reduction,
  value.var = "poverty_change"
)
step_columns <- setdiff(names(numbers), c("panel", "measure"))
numbers[, (step_columns) := lapply(.SD, round, 1), .SDcols = step_columns]
setnames(numbers, step_columns, paste0(step_columns, "% variance reduction"))
fwrite(numbers, "figure5_numbers.csv")

# Plot -------------------------------------------------------------------------

make_panel <- function(panel_name, x_title = NULL) {
  ggplot(
    results[panel == panel_name],
    aes(variance_reduction, poverty_change, colour = measure)
  ) +
    geom_line(linewidth = 0.5) +
    geom_point(size = 1) +
    scale_colour_manual(values = line_colours, name = NULL) +
    scale_x_continuous(breaks = seq(0, 100, by = 10)) +
    labs(title = panel_name, x = x_title, y = "Change in poverty (%)") +
    theme_bw(base_size = 11) +
    theme(
      plot.title = element_text(size = 11),
      panel.grid.minor = element_blank(),
      legend.position = if (is.null(x_title)) "none" else "bottom"
    )
}

figure5 <- make_panel("A. All households") +
  make_panel("B. Annually poor") +
  make_panel("C. Annually non-poor", x_title = "Variance reduction (%)") +
  plot_layout(ncol = 1)

ggsave(output_path, figure5, width = 5, height = 7.5, dpi = 300, bg = "white")
cat("Saved:", output_path, "\n")



##################################################################################################################################
##################################################################################################################################
#                                                                                                                                #
#                                  ============================================================                                  #
#                                               PART 3: NUMBERS QUOTED IN THE TEXT                                               #
#                                  ============================================================                                  #
#                                                                                                                                #
##################################################################################################################################
##################################################################################################################################

##################################################################################################################################
#                                                                                                                                #
#                         3.1 Weighted population counts, 2024 (uses poverty_2024_base from 2.5 Table 1)                         #
#                                                                                                                                #
##################################################################################################################################

# =============================================================
# 9. Weighted population counts, 2024
#    (same sample and weights as Table 1, expenditure, World Bank $3 line)
#
#    Note: the weights are not rescaled after the sample restrictions
#    (trimming, all three waves, anchor months), so the total is smaller
#    than the population the survey represents. Shares are the safer numbers.
# =============================================================

pop_counts_2024 <- poverty_2024_base %>%
  
  filter(!is.na(POVERTY_LINE_MONTHLY)) %>%
  
  group_by(HH_ID) %>%
  
  summarise(
    hh_weight  = mean(WAVE_PERSON_WEIGHT, na.rm = TRUE),
    avg_poor   = mean(PER_CAPITA_DEFLATED_EXP) < mean(POVERTY_LINE_MONTHLY),
    poor_waves = sum(PER_CAPITA_DEFLATED_EXP < POVERTY_LINE_MONTHLY),
    .groups = "drop"
  ) %>%
  
  summarise(
    `Total weighted population` =
      sum(hh_weight),
    `Poor on average` =
      sum(hh_weight[avg_poor]),
    `Not poor on average, but poor in at least one wave` =
      sum(hh_weight[!avg_poor & poor_waves > 0]),
    `Poor in at least one wave` =
      sum(hh_weight[poor_waves > 0])
  ) %>%
  
  pivot_longer(
    everything(),
    names_to = "Group",
    values_to = "Weighted people"
  ) %>%
  
  mutate(
    `Share (%)` = round(100 * `Weighted people` / `Weighted people`[1], 1),
    `Weighted people` = round(`Weighted people`)
  )

print(as.data.frame(pop_counts_2024), right = FALSE)

write.xlsx(
  pop_counts_2024,
  "weighted_population_counts_2024.xlsx",
  overwrite = TRUE
)






##################################################################################################################################
#                                                                                                                                #
#                      3.2 Population represented by the full survey, 2024 (raw CMIE files, before any sample restrictions)      #
#                                                                                                                                #
##################################################################################################################################

# Each raw consumption file covers one reference month and lists every sample household for that month
# (interviewed in the following four month slots), accepted or not. Following CMIE's "Weights" note (Nov 2020),
# population estimates use accepted households, weighted by the country-level month-slot weight multiplied by its
# non-response adjustment factor: R_HH_WGT_FOR_COUNTRY_MS x HH_NR_FOR_COUNTRY_MS.
# People = households x household size (midpoints of SIZE_GROUP, as in 1.2). Averaged over the 12 months of 2024.

survey_population_2024_by_month <- lapply(
  list.files(consumption_folder, pattern = "^consumption_pyramids_2024", full.names = TRUE),
  function(file) {
    read_csv(
      file,
      col_select = c(MONTH, RESPONSE_STATUS, R_HH_WGT_FOR_COUNTRY_MS, HH_NR_FOR_COUNTRY_MS, SIZE_GROUP),
      show_col_types = FALSE
    ) %>%
      filter(RESPONSE_STATUS == "Accepted") %>%
      mutate(
        HH_SIZE = case_when(
          str_detect(SIZE_GROUP, "11-15") ~ 13,
          str_detect(SIZE_GROUP, "> 15")  ~ 15,
          str_detect(SIZE_GROUP, "10\\+") ~ 11,
          str_detect(SIZE_GROUP, "8-10")  ~ 9,
          str_detect(SIZE_GROUP, "^1") ~ 1,
          str_detect(SIZE_GROUP, "^2") ~ 2,
          str_detect(SIZE_GROUP, "^3") ~ 3,
          str_detect(SIZE_GROUP, "^4") ~ 4,
          str_detect(SIZE_GROUP, "^5") ~ 5,
          str_detect(SIZE_GROUP, "^6") ~ 6,
          str_detect(SIZE_GROUP, "^7") ~ 7,
          TRUE ~ NA_real_
        ),
        ADJ_WEIGHT = R_HH_WGT_FOR_COUNTRY_MS * HH_NR_FOR_COUNTRY_MS
      ) %>%
      summarise(
        MONTH = first(MONTH),
        accepted_households  = n(),
        weighted_households  = sum(ADJ_WEIGHT, na.rm = TRUE),
        weighted_people      = sum(ADJ_WEIGHT * HH_SIZE, na.rm = TRUE)
      )
  }
) %>%
  bind_rows()

print(as.data.frame(survey_population_2024_by_month))

survey_population_2024 <- survey_population_2024_by_month %>%
  summarise(
    `Average weighted households per month, 2024` = round(mean(weighted_households)),
    `Average weighted people per month, 2024`     = round(mean(weighted_people))
  )

print(as.data.frame(survey_population_2024))

write.xlsx(
  list(
    `By month`     = survey_population_2024_by_month,
    `2024 average` = survey_population_2024
  ),
  "survey_population_2024.xlsx",
  overwrite = TRUE
)



##################################################################################################################################
#                                                                                                                                #
#                       3.3 CV numbers quoted in the text and SI Table S1 (weighted CV descriptive table)                        #
#Income, expenditure, expenditure without lumpy items, lumpy and food CVs: all / agricultural / non-agricultural / agri subgroups#
#                                                                                                                                #
##################################################################################################################################

###############################################################
#                                                             #
#   WEIGHTED DESCRIPTIVE TABLE FOR FINAL CV MEASURES          #
#                                                             #
#   Weight: mean FINAL_HH_WEIGHT within each household-year   #
#                                                             #
#   Years pooled: 2022, 2023, 2024, and 2025                 #
#                                                             #
###############################################################



# ------------------------------------------------
# Helper functions for weighted statistics
# ------------------------------------------------

weighted_sd <- function(x, w) {
  
  keep <-
    is.finite(x) &
    is.finite(w) &
    w > 0
  
  x <- x[keep]
  w <- w[keep]
  
  weighted_mean <-
    weighted.mean(
      x,
      w
    )
  
  sqrt(
    sum(
      w * (x - weighted_mean)^2
    ) /
      sum(w)
  )
}


weighted_quantile <- function(x, w, probability) {
  
  keep <-
    is.finite(x) &
    is.finite(w) &
    w > 0
  
  as.numeric(
    Hmisc::wtd.quantile(
      x = x[keep],
      weights = w[keep],
      probs = probability,
      normwt = TRUE,
      na.rm = TRUE
    )
  )
}


# ------------------------------------------------
# 1. Construct variables needed for the CVs
# ------------------------------------------------

cv_input <- filtered_income_exp_data %>%
  
  mutate(
    
    # Deflated lumpy expenditure
    DEFLATED_LUMPY_EXP =
      LUMPY_EXP * DEFLATE_FACTOR,
    
    # Per-capita deflated lumpy expenditure
    PER_CAPITA_DEFLATED_LUMPY_EXP =
      DEFLATED_LUMPY_EXP / HH_SIZE,
    
    # Combine three waves into one panel year
    PANEL_YEAR = case_when(
      WAVE_NO %in% c(25, 26, 27) ~ 2022,
      WAVE_NO %in% c(28, 29, 30) ~ 2023,
      WAVE_NO %in% c(31, 32, 33) ~ 2024,
      WAVE_NO %in% c(34, 35, 36) ~ 2025,
      TRUE ~ NA_real_
    ),
    
    # Agricultural versus non-agricultural households
    AGRI_GROUP = case_when(
      
      OCCUPATION_GROUP %in% c(
        "Agricultural Labourers",
        "Organised Farmers",
        "Small/Marginal Farmers"
      ) ~ "Agricultural HH",
      
      TRUE ~ "Non-agricultural HH"
    ),
    
    # Three agricultural subgroups
    AGRI_SUBGROUP = case_when(
      
      OCCUPATION_GROUP == "Agricultural Labourers" ~
        "Agricultural Labourers",
      
      OCCUPATION_GROUP == "Organised Farmers" ~
        "Organised Farmers",
      
      OCCUPATION_GROUP == "Small/Marginal Farmers" ~
        "Small/Marginal Farmers",
      
      TRUE ~ NA_character_
    )
  )


# ------------------------------------------------
# 2. Collapse to household-year level
# ------------------------------------------------
#
# Each retained row is one household-year.
#
# Each CV is:
#
#   standard deviation across the three waves
#   divided by
#   mean across the three waves
#
# The household-year weight is the mean of
# FINAL_HH_WEIGHT across the three waves.
#
# ------------------------------------------------

final_cv_df <- cv_input %>%
  
  group_by(
    HH_ID,
    PANEL_YEAR,
    AGRI_GROUP
  ) %>%
  
  summarise(
    
    # Number of observed waves
    n_waves =
      n_distinct(WAVE_NO),
    
    # Mean household weight across the three waves
    hh_year_weight =
      mean(
        FINAL_HH_WEIGHT,
        na.rm = TRUE
      ),
    
    # Agricultural subgroup
    AGRI_SUBGROUP =
      dplyr::first(
        AGRI_SUBGROUP[!is.na(AGRI_SUBGROUP)],
        default = NA_character_
      ),
    
    # Mean expenditure used in the regressions
    mean_exp =
      mean(
        PER_CAPITA_DEFLATED_EXP,
        na.rm = TRUE
      ),
    
    # Income CV
    cv_inc =
      sd(
        PER_CAPITA_DEFLATED_INC,
        na.rm = TRUE
      ) /
      mean(
        PER_CAPITA_DEFLATED_INC,
        na.rm = TRUE
      ),
    
    # Expenditure CV excluding lumpy expenditure
    cv_exp_without_lumpy =
      sd(
        PER_CAPITA_DEFLATED_EXP_WITHOUT_LUMPY,
        na.rm = TRUE
      ) /
      mean(
        PER_CAPITA_DEFLATED_EXP_WITHOUT_LUMPY,
        na.rm = TRUE
      ),
    
    # Total expenditure CV
    cv_exp =
      sd(
        PER_CAPITA_DEFLATED_EXP,
        na.rm = TRUE
      ) /
      mean(
        PER_CAPITA_DEFLATED_EXP,
        na.rm = TRUE
      ),
    
    # Lumpy expenditure CV
    cv_lumpy =
      sd(
        PER_CAPITA_DEFLATED_LUMPY_EXP,
        na.rm = TRUE
      ) /
      mean(
        PER_CAPITA_DEFLATED_LUMPY_EXP,
        na.rm = TRUE
      ),
    
    # Food expenditure CV
    cv_food =
      sd(
        PER_CAPITA_DEFLATED_FOOD_EXP,
        na.rm = TRUE
      ) /
      mean(
        PER_CAPITA_DEFLATED_FOOD_EXP,
        na.rm = TRUE
      ),
    
    .groups = "drop"
  ) %>%
  
  # Same balanced household-year restriction
  # used in the regressions
  filter(
    !is.na(PANEL_YEAR),
    n_waves == 3,
    !is.na(AGRI_GROUP),
    mean_exp > 0,
    is.finite(hh_year_weight),
    hh_year_weight > 0
  ) %>%
  
  mutate(
    log_mean_exp =
      log(mean_exp)
  ) %>%
  
  # Common sample across all five final CV measures
  filter(
    is.finite(log_mean_exp),
    is.finite(cv_inc),
    is.finite(cv_exp_without_lumpy),
    is.finite(cv_exp),
    is.finite(cv_lumpy),
    is.finite(cv_food)
  )


# ------------------------------------------------
# 3. Create the six descriptive groups
# ------------------------------------------------

cv_descriptive_source <- bind_rows(
  
  # All households
  final_cv_df %>%
    mutate(
      Group = "All households"
    ),
  
  # Agricultural and non-agricultural households
  final_cv_df %>%
    mutate(
      Group = AGRI_GROUP
    ),
  
  # Three agricultural subgroups
  final_cv_df %>%
    filter(
      !is.na(AGRI_SUBGROUP)
    ) %>%
    mutate(
      Group = AGRI_SUBGROUP
    )
) %>%
  
  select(
    Group,
    hh_year_weight,
    cv_inc,
    cv_exp_without_lumpy,
    cv_exp,
    cv_lumpy,
    cv_food
  )


# ------------------------------------------------
# 4. Calculate weighted descriptive statistics
# ------------------------------------------------

cv_descriptive_statistics <- cv_descriptive_source %>%
  
  pivot_longer(
    cols = c(
      cv_inc,
      cv_exp_without_lumpy,
      cv_exp,
      cv_lumpy,
      cv_food
    ),
    names_to = "Measure",
    values_to = "CV"
  ) %>%
  
  mutate(
    
    Measure = recode(
      Measure,
      cv_inc =
        "Income CV",
      cv_exp_without_lumpy =
        "Exp no lumpy CV",
      cv_exp =
        "Exp CV",
      cv_lumpy =
        "Lumpy CV",
      cv_food =
        "Food CV"
    ),
    
    Measure = factor(
      Measure,
      levels = c(
        "Income CV",
        "Exp no lumpy CV",
        "Exp CV",
        "Lumpy CV",
        "Food CV"
      )
    )
  ) %>%
  
  group_by(
    Group,
    Measure
  ) %>%
  
  summarise(
    
    # Raw number of household-year observations
    N =
      n(),
    
    # Sum of household expansion weights
    Weighted_N =
      sum(
        hh_year_weight,
        na.rm = TRUE
      ),
    
    Mean =
      weighted.mean(
        CV,
        hh_year_weight,
        na.rm = TRUE
      ),
    
    SD =
      weighted_sd(
        CV,
        hh_year_weight
      ),
    
    Median =
      weighted_quantile(
        CV,
        hh_year_weight,
        0.50
      ),
    
    P25 =
      weighted_quantile(
        CV,
        hh_year_weight,
        0.25
      ),
    
    P75 =
      weighted_quantile(
        CV,
        hh_year_weight,
        0.75
      ),
    
    P90 =
      weighted_quantile(
        CV,
        hh_year_weight,
        0.90
      ),
    
    # Minimum and maximum among positive-weight observations
    Min =
      min(
        CV,
        na.rm = TRUE
      ),
    
    Max =
      max(
        CV,
        na.rm = TRUE
      ),
    
    .groups = "drop"
  )


# ------------------------------------------------
# 5. Create publication-style table
# ------------------------------------------------
#
# Each group has three rows:
#
#   Mean (SD)
#   Median [P25, P75]
#   P90 [Min, Max]
#
# N remains the unweighted household-year count.
#
# ------------------------------------------------

cv_mean_sd <- cv_descriptive_statistics %>%
  
  transmute(
    Group,
    Statistic = "Mean (SD)",
    N = format(
      N,
      big.mark = ",",
      scientific = FALSE
    ),
    Measure,
    Value = sprintf(
      "%.3f (%.3f)",
      Mean,
      SD
    )
  )


cv_median_iqr <- cv_descriptive_statistics %>%
  
  transmute(
    Group,
    Statistic = "Median [P25, P75]",
    N = "",
    Measure,
    Value = sprintf(
      "%.3f [%.3f, %.3f]",
      Median,
      P25,
      P75
    )
  )


cv_p90_range <- cv_descriptive_statistics %>%
  
  transmute(
    Group,
    Statistic = "P90 [Min, Max]",
    N = "",
    Measure,
    Value = sprintf(
      "%.3f [%.3f, %.3f]",
      P90,
      Min,
      Max
    )
  )


cv_descriptive_table <- bind_rows(
  cv_mean_sd,
  cv_median_iqr,
  cv_p90_range
) %>%
  
  mutate(
    
    Group = factor(
      Group,
      levels = c(
        "All households",
        "Agricultural HH",
        "Non-agricultural HH",
        "Agricultural Labourers",
        "Organised Farmers",
        "Small/Marginal Farmers"
      )
    ),
    
    Statistic = factor(
      Statistic,
      levels = c(
        "Mean (SD)",
        "Median [P25, P75]",
        "P90 [Min, Max]"
      )
    )
  ) %>%
  
  arrange(
    Group,
    Statistic
  ) %>%
  
  pivot_wider(
    id_cols = c(
      Group,
      Statistic,
      N
    ),
    names_from = Measure,
    values_from = Value
  ) %>%
  
  mutate(
    Group = as.character(Group),
    Statistic = as.character(Statistic)
  )


# ------------------------------------------------
# 6. Display results
# ------------------------------------------------

print(cv_descriptive_table)

# View(cv_descriptive_table)

# View(cv_descriptive_statistics)


# ------------------------------------------------
# 7. Sample checks
# ------------------------------------------------

cat(
  "Final household-year sample:",
  nrow(final_cv_df),
  "\n"
)

cat(
  "Unique households:",
  n_distinct(final_cv_df$HH_ID),
  "\n"
)

cat(
  "Panel years included:",
  paste(
    sort(
      unique(final_cv_df$PANEL_YEAR)
    ),
    collapse = ", "
  ),
  "\n"
)

table(
  final_cv_df$PANEL_YEAR,
  useNA = "ifany"
)

table(
  final_cv_df$AGRI_GROUP,
  useNA = "ifany"
)

table(
  final_cv_df$AGRI_SUBGROUP,
  useNA = "ifany"
)


# ------------------------------------------------
# 8. Export to Excel
# ------------------------------------------------

openxlsx::write.xlsx(
  
  list(
    
    "Formatted weighted table" =
      cv_descriptive_table,
    
    "Full weighted statistics" =
      cv_descriptive_statistics,
    
    "Final HH-year CV data" =
      final_cv_df
  ),
  
  file =
    "CV_descriptive_table_weighted.xlsx",
  
  overwrite =
    TRUE
)



##################################################################################################################################
#                                                                                                                                #
#                      3.4 Household-waves and "poor waves", 2024 (quoted in the text after Table 1)                             #
#                                    Same 2024 sample and weights as Table 1 (section 2.5)                                       #
#                                                                                                                                #
##################################################################################################################################

# Households observed in all three 2024 waves; one row per household-wave.
# A "poor wave" = per-capita deflated expenditure below the monthly World Bank $3 line.
# Weighted share uses the wave-specific person weight (R_HH_WGT_FOR_COUNTRY_MS x HH_SIZE), as in Table 1.

waves_2024 <- filtered_income_exp_data %>%
  filter(
    WAVE_NO %in% c(31, 32, 33),
    !is.na(OCCUPATION_GROUP),
    !is.na(PER_CAPITA_DEFLATED_INC),
    !is.na(PER_CAPITA_DEFLATED_EXP),
    !is.na(R_HH_WGT_FOR_COUNTRY_MS), R_HH_WGT_FOR_COUNTRY_MS > 0,
    !is.na(HH_SIZE), HH_SIZE > 0,
    !is.na(POVERTY_LINE_MONTHLY)
  ) %>%
  group_by(HH_ID) %>%
  filter(n_distinct(WAVE_NO) == 3) %>%
  ungroup() %>%
  mutate(
    WAVE_PERSON_WEIGHT = R_HH_WGT_FOR_COUNTRY_MS * HH_SIZE,
    POOR_WAVE = PER_CAPITA_DEFLATED_EXP < POVERTY_LINE_MONTHLY
  )

cat("Households:", n_distinct(waves_2024$HH_ID), "\n")
cat("Household-waves:", nrow(waves_2024), "\n")
cat("Poor waves:", sum(waves_2024$POOR_WAVE), "\n")
cat("Share poor, unweighted (%):", round(100 * mean(waves_2024$POOR_WAVE), 2), "\n")
cat("Share poor, weighted (%):",
    round(100 * sum(waves_2024$WAVE_PERSON_WEIGHT[waves_2024$POOR_WAVE]) / sum(waves_2024$WAVE_PERSON_WEIGHT), 2), "\n")



##################################################################################################################################
##################################################################################################################################
#                                                                                                                                #
#                                  ============================================================                                  #
#                                             PART 4: SUPPLEMENTARY INFORMATION (SI)                                             #
#                                  ============================================================                                  #
#                                                                                                                                #
##################################################################################################################################
##################################################################################################################################

# SI exhibits made elsewhere in this script: Table S1 (section 3.3), Figure S2 (section 2.2),
# Table S6 (section 2.5, relative-line version), Table S12 (Part 1, sample-construction counts).
# Tables S9-S11 and S15 come from CMIE documentation and need no code. Figure S4 is a diagram; Figure S5 is not produced here.


##################################################################################################################################
#                                                                                                                                #
#                   4.1 SI Tables S13 and S14: Tables 1 and 2 with CMIE's non-response adjustment factor, 2024                   #
#                                                                                                                                #
##################################################################################################################################

# Re-runs sections 2.5 (Table 1) and 2.6 (Table 2) with each wave's household weight multiplied by
# CMIE's non-response adjustment factor: R_HH_WGT_FOR_COUNTRY_MS x HH_NR_FOR_COUNTRY_MS.
# Everything else (sample, poverty line, definitions) is unchanged.
#
# Before running: Part 1 data loaded (filtered_income_exp_data) and the three settings from 2.4
# (Z_USD_PER_DAY, PPP_INR_PER_USD_2021, FGT_ALPHA).
#
# Outputs are written to the subfolder SI_nonresponse, so the main Table 1 and 2 files are not overwritten.
# Note: objects created by 2.5 and 2.6 (e.g. poverty_2024_base, pov_measures_table) are left holding the
# non-response versions. Rerun 2.5 and 2.6 before Part 3 to restore the main versions in memory.


# 1. Non-response factor from the raw monthly consumption files (Dec 2023 to Dec 2024 reference months)
nr_factor_2024 <- lapply(
  list.files(consumption_folder, pattern = "^consumption_pyramids_(202312|2024)", full.names = TRUE),
  function(file) {
    read_csv(
      file,
      col_select = c(HH_ID, MONTH, RESPONSE_STATUS, HH_NR_FOR_COUNTRY_MS),
      show_col_types = FALSE
    ) %>%
      filter(RESPONSE_STATUS == "Accepted") %>%
      mutate(MONTH_DATE = dmy(paste0("01 ", MONTH))) %>%
      select(HH_ID, MONTH_DATE, HH_NR_FOR_COUNTRY_MS)
  }
) %>%
  bind_rows() %>%
  distinct(HH_ID, MONTH_DATE, .keep_all = TRUE)

# 2. Swap in the adjusted weight (the main data is kept and restored at the end)
filtered_income_exp_data_main <- filtered_income_exp_data

filtered_income_exp_data <- filtered_income_exp_data %>%
  left_join(nr_factor_2024, by = c("HH_ID", "MONTH_DATE")) %>%
  mutate(R_HH_WGT_FOR_COUNTRY_MS = R_HH_WGT_FOR_COUNTRY_MS * HH_NR_FOR_COUNTRY_MS)

# Check: every 2024 observation should have a non-response factor (should print 0)
cat("2024 rows (waves 31-33) without a non-response factor:",
    sum(filtered_income_exp_data$WAVE_NO %in% c(31, 32, 33) & is.na(filtered_income_exp_data$HH_NR_FOR_COUNTRY_MS)), "\n")
print(summary(filtered_income_exp_data$HH_NR_FOR_COUNTRY_MS[filtered_income_exp_data$WAVE_NO %in% c(31, 32, 33)]))

# 3. Re-run sections 2.5 and 2.6 of this script on the adjusted weights
# SCRIPT_PATH is set at the top of the script
script_lines <- readLines(SCRIPT_PATH, warn = FALSE)

run_section <- function(start_text, end_text) {
  s <- grep(start_text, script_lines, fixed = TRUE)[1]
  e <- grep(end_text, script_lines, fixed = TRUE)[1] - 1
  eval(parse(text = script_lines[s:e]), envir = globalenv())
}

dir.create("SI_nonresponse", showWarnings = FALSE)
old_wd <- setwd("SI_nonresponse")

run_section("2.5 Table 1 and SI Table S6", "2.6 Table 2, 2024")
run_section("2.6 Table 2, 2024", "2.7 Figure 4 (Josh)")

setwd(old_wd)

# 4. Results (non-response adjusted)
cat("\nSI: Table 1 with non-response factor (World Bank $3 line):\n")
print(as.data.frame(wb_results$wide_table), right = FALSE)
cat("\nSI: Table 2 with non-response factor:\n")
print(as.data.frame(pov_measures_table), right = FALSE)

# 5. Restore the main data
filtered_income_exp_data <- filtered_income_exp_data_main
rm(filtered_income_exp_data_main)


##################################################################################################################################
#                                                                                                                                #
#                        4.2 SI Figure S1: Income CV minus expenditure CV by occupation (from final_CV.R)                        #
#                                    Change: View() calls commented out; nothing else changed                                    #
#                                                                                                                                #
##################################################################################################################################


agri_occ_summary <- filtered_income_exp_data %>%
  
  mutate(
    
    PANEL_YEAR = case_when(
      WAVE_NO %in% c(25,26,27) ~ 2022,
      WAVE_NO %in% c(28,29,30) ~ 2023,
      WAVE_NO %in% c(31,32,33) ~ 2024,
      WAVE_NO %in% c(34,35,36) ~ 2025,
      TRUE ~ NA_real_
    ),
    
    AGRI_GROUP = case_when(
      OCCUPATION_GROUP %in% c(
        "Agricultural Labourers",
        "Organised Farmers",
        "Small/Marginal Farmers"
      ) ~ "Agricultural HH",
      TRUE ~ "Non-agricultural HH"
    )
  ) %>%
  
  filter(
    !is.na(PANEL_YEAR),
    !is.na(AGRI_GROUP),
    !is.na(OCCUPATION_GROUP),
    !is.na(FINAL_HH_WEIGHT),
    FINAL_HH_WEIGHT > 0
  ) %>%
  
  # ------------------------------------------------
# Step 1: Collapse monthly/wave data to HH-year data
# ------------------------------------------------
# Each row after this step is one HH-year.
# Example: one household in 2022 using waves 25,26,27.

group_by(
  HH_ID,
  PANEL_YEAR,
  AGRI_GROUP,
  OCCUPATION_GROUP
) %>%
  
  summarise(
    
    n_waves =
      n_distinct(WAVE_NO),
    
    hh_weight =
      mean(FINAL_HH_WEIGHT, na.rm = TRUE),
    
    mean_exp =
      mean(PER_CAPITA_DEFLATED_EXP, na.rm = TRUE),
    
    cv_inc =
      sd(PER_CAPITA_DEFLATED_INC, na.rm = TRUE) /
      mean(PER_CAPITA_DEFLATED_INC, na.rm = TRUE),
    
    cv_exp =
      sd(PER_CAPITA_DEFLATED_EXP, na.rm = TRUE) /
      mean(PER_CAPITA_DEFLATED_EXP, na.rm = TRUE),
    
    .groups = "drop"
  ) %>%
  
  # ------------------------------------------------
# Step 2: Keep only complete HH-years
# ------------------------------------------------
# This does NOT mean every household appears only 3 times.
# It means every retained household-year has exactly 3 waves.

filter(
  n_waves == 3,
  mean_exp > 0,
  !is.na(hh_weight),
  hh_weight > 0,
  is.finite(cv_inc),
  is.finite(cv_exp)
) %>%
  
  # ------------------------------------------------
# Step 3: Aggregate HH-years to subgroup level
# ------------------------------------------------

group_by(
  AGRI_GROUP,
  OCCUPATION_GROUP
) %>%
  
  summarise(
    
    n =
      n(),
    
    weighted_n =
      sum(hh_weight, na.rm = TRUE),
    
    mean_cv_inc =
      weighted.mean(cv_inc, hh_weight, na.rm = TRUE),
    
    median_cv_inc =
      as.numeric(
        Hmisc::wtd.quantile(
          cv_inc,
          weights = hh_weight,
          probs = 0.5,
          na.rm = TRUE
        )
      ),
    
    min_cv_inc =
      min(cv_inc, na.rm = TRUE),
    
    max_cv_inc =
      max(cv_inc, na.rm = TRUE),
    
    mean_cv_exp =
      weighted.mean(cv_exp, hh_weight, na.rm = TRUE),
    
    median_cv_exp =
      as.numeric(
        Hmisc::wtd.quantile(
          cv_exp,
          weights = hh_weight,
          probs = 0.5,
          na.rm = TRUE
        )
      ),
    
    min_cv_exp =
      min(cv_exp, na.rm = TRUE),
    
    max_cv_exp =
      max(cv_exp, na.rm = TRUE),
    
    cv_gap_inc_minus_exp =
      mean_cv_inc - mean_cv_exp,
    
    mean_log_exp =
      weighted.mean(log(mean_exp), hh_weight, na.rm = TRUE),
    
    median_log_exp =
      as.numeric(
        Hmisc::wtd.quantile(
          log(mean_exp),
          weights = hh_weight,
          probs = 0.5,
          na.rm = TRUE
        )
      ),
    
    min_log_exp =
      min(log(mean_exp), na.rm = TRUE),
    
    max_log_exp =
      max(log(mean_exp), na.rm = TRUE),
    
    mean_exp_subgroup =
      weighted.mean(mean_exp, hh_weight, na.rm = TRUE),
    
    median_exp =
      as.numeric(
        Hmisc::wtd.quantile(
          mean_exp,
          weights = hh_weight,
          probs = 0.5,
          na.rm = TRUE
        )
      ),
    
    min_exp =
      min(mean_exp, na.rm = TRUE),
    
    max_exp =
      max(mean_exp, na.rm = TRUE),
    
    .groups = "drop"
  ) %>%
  
  mutate(
    sample_share =
      round(
        100 * weighted_n / sum(weighted_n),
        2
      )
  ) %>%
  
  arrange(
    AGRI_GROUP,
    desc(n)
  )

print(agri_occ_summary)

# View(agri_occ_summary)

# ------------------------------------------------
# Order summary by subgroup median expenditure
# ------------------------------------------------

agri_occ_summary <- agri_occ_summary %>%
  arrange(median_exp)

print(agri_occ_summary)

# View(agri_occ_summary)

# ------------------------------------------------
# Export occupation summary table to Excel
# ------------------------------------------------

openxlsx::write.xlsx(
  agri_occ_summary,
  "25May_agri_occupation_summary.xlsx",
  overwrite = TRUE
)


# ------------------------------------------------
# Ranked occupation plot
# x = Mean (Income CV − Expenditure CV)
# y = occupation groups ordered by median expenditure
# color = agricultural status
# size = weighted sample
# ------------------------------------------------

occupation_rank_plot_data <- agri_occ_summary %>%
  
  arrange(median_exp) %>%
  
  mutate(
    
    occupation_label =
      paste0(
        OCCUPATION_GROUP,
        " | median exp: ",
        round(median_exp,0)
      ),
    
    occupation_label =
      factor(
        occupation_label,
        levels = occupation_label
      )
  )

occupation_rank_plot <- ggplot(
  occupation_rank_plot_data,
  aes(
    x = cv_gap_inc_minus_exp,
    y = occupation_label,
    color = AGRI_GROUP,
    size = weighted_n
  )
) +
  
  geom_point(
    alpha = 0.85
  ) +
  
  geom_vline(
    xintercept = 0,
    linetype = "dashed",
    color = "grey50"
  ) +
  
  labs(
    
    title =
      "Mean Income CV − Expenditure CV by Occupation Group",
    
    subtitle =
      "Occupation groups ordered by median monthly per-capita expenditure",
    
    x =
      "Mean (Income CV − Expenditure CV)",
    
    y = "",
    
    color =
      "Agricultural status",
    
    size =
      "Weighted sample"
  ) +
  
  theme_minimal() +
  
  theme(
    
    plot.title =
      element_text(hjust = 0.5),
    
    plot.subtitle =
      element_text(hjust = 0.5),
    
    legend.position =
      "right",
    
    axis.text.y =
      element_text(size = 8)
  )

print(
  occupation_rank_plot
)

ggsave(
  "25May_CVGap_IncomeMinusExp_by_occupation_ranked_medianExp_HHYears.png",
  occupation_rank_plot,
  width = 12,
  height = 9,
  dpi = 300
)


##################################################################################################################################
#                                                                                                                                #
#                 4.3 SI Tables S5, S7, S8 and Figure S3: composition tables, sample composition and pie charts                  #
#          (from final_pov_exposure_table_piecharts.R, after section 8; needs 2.5 run first: it reads the 2.5 workbook)          #
#                                    Change: View() calls commented out; nothing else changed                                    #
#                                                                                                                                #
##################################################################################################################################

###############################################################
#                                                             #
#   WORLD BANK $3/DAY POVERTY COMPOSITION PIE CHARTS          #
#   2024                                                      #
#                                                             #
#   Eight charts:                                             #
#                                                             #
#   1. All households, income                                 #
#   2. All households, expenditure                            #
#   3. Agricultural households, expenditure                   #
#   4. Non-agricultural households, expenditure               #
#                                                             #
#   Left column: population share                             #
#   Right column: share of poor waves                         #
#                                                             #
#   Note on weights:                                          #
#   Household-level population shares use the average of      #
#   R_HH_WGT_FOR_COUNTRY_MS * HH_SIZE across the three        #
#   2024 waves. Poor-wave shares use the wave-specific value  #
#   of R_HH_WGT_FOR_COUNTRY_MS * HH_SIZE.                     #
#                                                             #
###############################################################



# =============================================================
# 1. Locate the final combined Excel workbook
# =============================================================

excel_files <- list.files(
  path = ".",
  pattern = "_poverty_exposure_2024_both_definitions\\.xlsx$",
  full.names = TRUE
)

if (length(excel_files) == 0) {
  stop(
    paste(
      "The final combined poverty workbook was not found.",
      "Place it in the current working directory."
    )
  )
}

# Use the most recently modified matching workbook
file_path <- excel_files[
  which.max(file.info(excel_files)$mtime)
]

cat("Reading:\n", file_path, "\n")


# =============================================================
# 2. Read the World Bank table
# =============================================================

wb_table <- read_excel(
  path = file_path,
  sheet = "World Bank $3"
)


# =============================================================
# 3. Define and order the four poverty categories
# =============================================================

category_levels <- c(
  "Always poor",
  "Poor annually, but sometimes not poor",
  "Not poor annually, but sometimes poor",
  "Never poor"
)

wb_table <- wb_table %>%
  mutate(
    `Poverty measure` =
      str_squish(as.character(`Poverty measure`)),
    
    Category =
      str_squish(as.character(Category)),
    
    Category = case_when(
      str_to_lower(Category) == "always poor" ~
        "Always poor",
      
      str_to_lower(Category) ==
        "poor annually, but sometimes not poor" ~
        "Poor annually, but sometimes not poor",
      
      str_to_lower(Category) ==
        "not poor annually, but sometimes poor" ~
        "Not poor annually, but sometimes poor",
      
      str_to_lower(Category) == "never poor" ~
        "Never poor",
      
      TRUE ~ Category
    )
  ) %>%
  
  filter(
    Category %in% category_levels
  )


# =============================================================
# 4. Construct the four requested rows
# =============================================================

plot_data <- bind_rows(
  
  # All households, income
  wb_table %>%
    filter(`Poverty measure` == "Income") %>%
    transmute(
      panel = "All households\nIncome",
      Category,
      `Share of population` =
        as.numeric(
          `All households: Share of population (%)`
        ),
      `Share of poor waves` =
        as.numeric(
          `All households: Share of poor waves (%)`
        )
    ),
  
  # All households, expenditure
  wb_table %>%
    filter(`Poverty measure` == "Expenditure") %>%
    transmute(
      panel = "All households\nExpenditure",
      Category,
      `Share of population` =
        as.numeric(
          `All households: Share of population (%)`
        ),
      `Share of poor waves` =
        as.numeric(
          `All households: Share of poor waves (%)`
        )
    ),
  
  # Agricultural households, expenditure
  wb_table %>%
    filter(`Poverty measure` == "Expenditure") %>%
    transmute(
      panel = "Agricultural households\nExpenditure",
      Category,
      `Share of population` =
        as.numeric(
          `Agricultural: Share of population (%)`
        ),
      `Share of poor waves` =
        as.numeric(
          `Agricultural: Share of poor waves (%)`
        )
    ),
  
  # Non-agricultural households, expenditure
  wb_table %>%
    filter(`Poverty measure` == "Expenditure") %>%
    transmute(
      panel = "Non-agricultural households\nExpenditure",
      Category,
      `Share of population` =
        as.numeric(
          `Non-Agricultural: Share of population (%)`
        ),
      `Share of poor waves` =
        as.numeric(
          `Non-Agricultural: Share of poor waves (%)`
        )
    )
)


# =============================================================
# 5. Convert to plotting format
# =============================================================

plot_data <- plot_data %>%
  
  pivot_longer(
    cols = c(
      `Share of population`,
      `Share of poor waves`
    ),
    names_to = "metric",
    values_to = "percentage"
  ) %>%
  
  mutate(
    panel = factor(
      panel,
      levels = c(
        "All households\nIncome",
        "All households\nExpenditure",
        "Agricultural households\nExpenditure",
        "Non-agricultural households\nExpenditure"
      )
    ),
    
    metric = factor(
      metric,
      levels = c(
        "Share of population",
        "Share of poor waves"
      )
    ),
    
    Category = factor(
      Category,
      levels = category_levels
    ),
    
    # Do not print labels for very small slices
    percentage_label = if_else(
      percentage >= 4,
      paste0(round(percentage, 1), "%"),
      ""
    )
  )


# =============================================================
# 6. Check that each pie sums to approximately 100%
# =============================================================

pie_checks <- plot_data %>%
  group_by(panel, metric) %>%
  summarise(
    total = sum(percentage, na.rm = TRUE),
    .groups = "drop"
  )

print(pie_checks)


# =============================================================
# 7. Create the eight pie charts
# =============================================================

# Muted color palette
poverty_colors <- c(
  "Always poor" = "#8C6D70",
  "Poor annually, but sometimes not poor" = "#C49A8A",
  "Not poor annually, but sometimes poor" = "#A8B79D",
  "Never poor" = "#8FA7B3"
)

poverty_pies <- ggplot(
  plot_data,
  aes(
    x = "",
    y = percentage,
    fill = Category
  )
) +
  
  geom_col(
    width = 1,
    color = "white",
    linewidth = 0.5
  ) +
  
  geom_text(
    aes(label = percentage_label),
    position = position_stack(vjust = 0.5),
    size = 3.5,
    fontface = "bold"
  ) +
  
  coord_polar(theta = "y") +
  
  facet_grid(
    rows = vars(panel),
    cols = vars(metric),
    switch = "y"
  ) +
  
  scale_fill_manual(values = poverty_colors) +
  
  guides(
    fill = guide_legend(
      nrow = 2,
      byrow = TRUE
    )
  ) +
  
  theme_void() +
  
  theme(
    plot.title = element_text(
      size = 18,
      face = "bold",
      hjust = 0.5,
      margin = margin(b = 15)
    ),
    
    strip.background = element_blank(),
    
    strip.text.x = element_text(
      size = 12,
      face = "bold",
      margin = margin(b = 8)
    ),
    
    strip.text.y.left = element_text(
      size = 11,
      face = "bold",
      angle = 0,
      hjust = 1,
      lineheight = 0.95,
      margin = margin(r = 12)
    ),
    
    strip.placement = "outside",
    
    panel.spacing.x = grid::unit(1.5, "cm"),
    panel.spacing.y = grid::unit(0.6, "cm"),
    
    legend.position = "bottom",
    
    legend.text = element_text(
      size = 10
    ),
    
    plot.margin = margin(
      t = 15,
      r = 20,
      b = 10,
      l = 20
    )
  )


# =============================================================
# 8. Display
# =============================================================

print(poverty_pies)


# =============================================================
# 9. Save
# =============================================================

ggsave(
  filename = "2024_WB_poverty_exposure_pies.png",
  plot = poverty_pies,
  width = 11,
  height = 12,
  units = "in",
  dpi = 400,
  bg = "white"
)

cat("\nFiles saved:\n")
cat("2024_WB_poverty_exposure_pies.png\n")


# =============================================================
# Plot only: All households, expenditure
# =============================================================

all_hh_exp_data <- plot_data %>%
  filter(
    panel == "All households\nExpenditure"
  )

all_hh_exp_pies <- ggplot(
  all_hh_exp_data,
  aes(
    x = "",
    y = percentage,
    fill = Category
  )
) +
  
  geom_col(
    width = 1,
    color = "white",
    linewidth = 0.5
  ) +
  
  geom_text(
    aes(label = percentage_label),
    position = position_stack(vjust = 0.5),
    size = 4,
    fontface = "bold"
  ) +
  
  coord_polar(theta = "y") +
  
  facet_wrap(
    ~ metric,
    nrow = 1
  ) +
  
  scale_fill_manual(
    values = poverty_colors,
    drop = FALSE
  ) +
  
  guides(
    fill = guide_legend(
      nrow = 2,
      byrow = TRUE
    )
  ) +
  
  theme_void() +
  
  theme(
    plot.title = element_text(
      size = 17,
      face = "bold",
      hjust = 0.5,
      margin = margin(b = 15)
    ),
    
    strip.background = element_blank(),
    
    strip.text = element_text(
      size = 12,
      face = "bold",
      margin = margin(b = 8)
    ),
    
    panel.spacing.x = grid::unit(1.5, "cm"),
    
    legend.position = "bottom",
    
    legend.text = element_text(
      size = 10
    ),
    
    plot.margin = margin(
      t = 15,
      r = 20,
      b = 10,
      l = 20
    )
  )

print(all_hh_exp_pies)


# Save
ggsave(
  filename = "2024_WB_all_households_expenditure_pies.png",
  plot = all_hh_exp_pies,
  width = 9,
  height = 6,
  units = "in",
  dpi = 400,
  bg = "white"
)


###############################################################
#                                                             #
#   SAMPLE COMPOSITION AND 2024 POVERTY COMPOSITION           #
#                                                             #
#   This workbook does three things:                          #
#                                                             #
#   1. Compares the composition of the full sample, the       #
#      final analytical sample, and the 2024 poverty sample.  #
#                                                             #
#   2. Shows the rural/urban and occupational composition     #
#      of each World Bank expenditure-poverty category.       #
#                                                             #
#   3. Repeats the poverty-category table using the relative  #
#      expenditure-poverty definition.                        #
#                                                             #
#   Weighting:                                                #
#                                                             #
#   - Full and final samples: one HH-year observation,        #
#     weighted using FINAL_HH_WEIGHT.                          #
#                                                             #
#   - 2024 poverty sample: one household, weighted using      #
#     its average person weight across waves 31, 32 and 33.   #
#                                                             #
###############################################################




# =============================================================
# 1. Categories used in the tables
# =============================================================

agricultural_occupations <- c(
  "Agricultural Labourers",
  "Organised Farmers",
  "Small/Marginal Farmers"
)

residence_levels <- c(
  "Rural",
  "Urban"
)

occupation_levels <- c(
  "Non-Agricultural",
  "Agricultural Labourers",
  "Organised Farmers",
  "Small/Marginal Farmers"
)

poverty_category_levels <- c(
  "All households",
  "Always poor",
  "Poor annually, but sometimes not poor",
  "Not poor annually, but sometimes poor",
  "Never poor"
)

sample_levels <- c(
  "Full sample (%)",
  "Final analytical sample (%)",
  "2024 balanced poverty sample (%)"
)


# =============================================================
# 2. Small helper functions
# =============================================================

check_variables <- function(data, variables, data_name) {
  
  missing_variables <- setdiff(
    variables,
    names(data)
  )
  
  if (length(missing_variables) > 0) {
    
    stop(
      paste0(
        data_name,
        " is missing: ",
        paste(
          missing_variables,
          collapse = ", "
        )
      )
    )
  }
}


first_nonmissing <- function(x) {
  
  x <- as.character(x)
  
  x <- x[
    !is.na(x) &
      str_trim(x) != ""
  ]
  
  if (length(x) == 0) {
    return(NA_character_)
  }
  
  x[1]
}


assign_panel_year <- function(wave_number) {
  
  case_when(
    wave_number %in% c(25, 26, 27) ~ 2022L,
    wave_number %in% c(28, 29, 30) ~ 2023L,
    wave_number %in% c(31, 32, 33) ~ 2024L,
    wave_number %in% c(34, 35, 36) ~ 2025L,
    TRUE ~ NA_integer_
  )
}


classify_residence <- function(x) {
  
  x <- str_to_upper(
    str_trim(
      as.character(x)
    )
  )
  
  case_when(
    x == "RURAL" ~ "Rural",
    x == "URBAN" ~ "Urban",
    TRUE ~ NA_character_
  )
}


classify_occupation <- function(x) {
  
  x <- str_trim(
    as.character(x)
  )
  
  case_when(
    x %in% agricultural_occupations ~ x,
    
    !is.na(x) &
      x != "" ~ "Non-Agricultural",
    
    TRUE ~ NA_character_
  )
}


# =============================================================
# 3. Create the corresponding weight for the full sample
#
# This follows the exact construction of FINAL_HH_WEIGHT:
#
# average monthly household weight
# multiplied by
# average household size
#
# The new variable is called FULL_SAMPLE_HH_WEIGHT.
# =============================================================

full_sample_hh_weights <- final_merged_data %>%
  
  filter(
    !is.na(HH_ID)
  ) %>%
  
  group_by(HH_ID) %>%
  
  summarise(
    AVG_MONTHLY_HH_WEIGHT_FULL = mean(
      R_HH_WGT_FOR_COUNTRY_MS,
      na.rm = TRUE
    ),
    
    AVG_HH_SIZE_FULL = mean(
      HH_SIZE,
      na.rm = TRUE
    ),
    
    FULL_SAMPLE_HH_WEIGHT =
      AVG_MONTHLY_HH_WEIGHT_FULL *
      AVG_HH_SIZE_FULL,
    
    .groups = "drop"
  )


# Remove an older version first, in case this code is rerun.

final_merged_data <- final_merged_data %>%
  
  select(
    -any_of("FULL_SAMPLE_HH_WEIGHT")
  ) %>%
  
  left_join(
    full_sample_hh_weights %>%
      select(
        HH_ID,
        FULL_SAMPLE_HH_WEIGHT
      ),
    by = "HH_ID"
  )


# Check that the variable was created.

cat(
  "Full-sample households with a valid weight:",
  sum(
    !is.na(
      full_sample_hh_weights$FULL_SAMPLE_HH_WEIGHT
    ) &
      full_sample_hh_weights$FULL_SAMPLE_HH_WEIGHT > 0
  ),
  "\n"
)


# =============================================================
# Create one HH-year observation for each sample
#
# The full sample uses FULL_SAMPLE_HH_WEIGHT.
# The final sample uses FINAL_HH_WEIGHT.
# =============================================================

prepare_hhyear_sample <- function(
    data,
    data_name,
    weight_variable
) {
  
  required_variables <- c(
    "HH_ID",
    "WAVE_NO",
    "OCCUPATION_GROUP",
    "REGION_TYPE",
    weight_variable
  )
  
  check_variables(
    data = data,
    variables = required_variables,
    data_name = data_name
  )
  
  
  hhyear_data <- data %>%
    
    mutate(
      WAVE_NO_NUM = suppressWarnings(
        as.integer(
          as.character(WAVE_NO)
        )
      ),
      
      PANEL_YEAR = assign_panel_year(
        WAVE_NO_NUM
      ),
      
      RURALITY = classify_residence(
        REGION_TYPE
      ),
      
      OCCUPATION_DETAIL = classify_occupation(
        OCCUPATION_GROUP
      ),
      
      INPUT_WEIGHT = .data[[weight_variable]]
    ) %>%
    
    filter(
      !is.na(HH_ID),
      !is.na(PANEL_YEAR),
      !is.na(INPUT_WEIGHT),
      INPUT_WEIGHT > 0
    ) %>%
    
    group_by(
      HH_ID,
      PANEL_YEAR
    ) %>%
    
    summarise(
      # The household-level weight is repeated on the monthly
      # records, so retain one value for each HH-year.
      
      ANALYSIS_WEIGHT = mean(
        INPUT_WEIGHT,
        na.rm = TRUE
      ),
      
      RURALITY = first_nonmissing(
        RURALITY
      ),
      
      OCCUPATION_DETAIL = first_nonmissing(
        OCCUPATION_DETAIL
      ),
      
      number_of_waves = n_distinct(
        WAVE_NO_NUM
      ),
      
      .groups = "drop"
    )
  
  
  if (any(is.na(hhyear_data$RURALITY))) {
    
    stop(
      paste0(
        data_name,
        " contains HH-years with missing or unrecognised REGION_TYPE."
      )
    )
  }
  
  
  if (any(is.na(hhyear_data$OCCUPATION_DETAIL))) {
    
    stop(
      paste0(
        data_name,
        " contains HH-years with missing OCCUPATION_GROUP."
      )
    )
  }
  
  
  hhyear_data
}


# Full sample

full_hhyear_sample <- prepare_hhyear_sample(
  data = final_merged_data,
  data_name = "final_merged_data",
  weight_variable = "FULL_SAMPLE_HH_WEIGHT"
)


# Final analytical sample

final_hhyear_sample <- prepare_hhyear_sample(
  data = filtered_income_exp_data,
  data_name = "filtered_income_exp_data",
  weight_variable = "FINAL_HH_WEIGHT"
)


# =============================================================
# 4. Recreate the exact 2024 balanced sample used by the
#    poverty-exposure table
#
# The sample is restricted to:
#   - waves 31, 32 and 33;
#   - non-missing income and expenditure;
#   - positive survey weights and household size;
#   - households observed in all three waves.
# =============================================================

required_2024_variables <- c(
  "HH_ID",
  "WAVE_NO",
  "OCCUPATION_GROUP",
  "REGION_TYPE",
  "PER_CAPITA_DEFLATED_INC",
  "PER_CAPITA_DEFLATED_EXP",
  "R_HH_WGT_FOR_COUNTRY_MS",
  "HH_SIZE",
  "POVERTY_LINE_MONTHLY"
)

check_variables(
  data = filtered_income_exp_data,
  variables = required_2024_variables,
  data_name = "filtered_income_exp_data"
)


poverty_2024_before_balance <- filtered_income_exp_data %>%
  
  mutate(
    WAVE_NO_NUM = suppressWarnings(
      as.integer(
        as.character(WAVE_NO)
      )
    ),
    
    # Person represented by each HH-wave observation.
    
    WAVE_PERSON_WEIGHT =
      R_HH_WGT_FOR_COUNTRY_MS * HH_SIZE,
    
    RURALITY = classify_residence(
      REGION_TYPE
    ),
    
    OCCUPATION_DETAIL = classify_occupation(
      OCCUPATION_GROUP
    )
  ) %>%
  
  filter(
    WAVE_NO_NUM %in% c(31, 32, 33),
    !is.na(HH_ID),
    !is.na(WAVE_NO_NUM),
    !is.na(OCCUPATION_GROUP),
    !is.na(PER_CAPITA_DEFLATED_INC),
    !is.na(PER_CAPITA_DEFLATED_EXP),
    !is.na(R_HH_WGT_FOR_COUNTRY_MS),
    R_HH_WGT_FOR_COUNTRY_MS > 0,
    !is.na(HH_SIZE),
    HH_SIZE > 0
  )


# There should be one row per household-wave.

duplicate_2024_rows <- poverty_2024_before_balance %>%
  
  count(
    HH_ID,
    WAVE_NO_NUM,
    name = "number_of_rows"
  ) %>%
  
  filter(
    number_of_rows > 1
  )


if (nrow(duplicate_2024_rows) > 0) {
  
  stop(
    paste0(
      "The 2024 data contain ",
      nrow(duplicate_2024_rows),
      " duplicated HH-wave combinations."
    )
  )
}


poverty_2024_base <- poverty_2024_before_balance %>%
  
  group_by(HH_ID) %>%
  
  mutate(
    number_2024_waves = n_distinct(
      WAVE_NO_NUM
    )
  ) %>%
  
  ungroup() %>%
  
  filter(
    number_2024_waves == 3
  )


# Confirm that every retained household has exactly three rows.

balance_check <- poverty_2024_base %>%
  
  count(
    HH_ID,
    name = "number_of_rows"
  )


if (any(balance_check$number_of_rows != 3)) {
  
  stop(
    "The retained 2024 sample does not contain exactly three rows per household."
  )
}


if (any(is.na(poverty_2024_base$RURALITY))) {
  
  stop(
    "The 2024 poverty sample contains missing or unrecognised REGION_TYPE values."
  )
}


if (any(is.na(poverty_2024_base$OCCUPATION_DETAIL))) {
  
  stop(
    "The 2024 poverty sample contains missing OCCUPATION_GROUP values."
  )
}


# One household record for the 2024 sample-composition column.
#
# This is the same household-level weight used in the poverty
# table: the mean of the three wave-specific person weights.

sample_2024_households <- poverty_2024_base %>%
  
  group_by(HH_ID) %>%
  
  summarise(
    ANALYSIS_WEIGHT = mean(
      WAVE_PERSON_WEIGHT,
      na.rm = TRUE
    ),
    
    RURALITY = first_nonmissing(
      RURALITY
    ),
    
    OCCUPATION_DETAIL = first_nonmissing(
      OCCUPATION_DETAIL
    ),
    
    .groups = "drop"
  )


# =============================================================
# 5. Function for a weighted percentage distribution
# =============================================================

calculate_weighted_distribution <- function(
    data,
    category_variable,
    category_levels
) {
  
  distribution_data <- data %>%
    
    filter(
      !is.na(.data[[category_variable]]),
      .data[[category_variable]] %in% category_levels,
      !is.na(ANALYSIS_WEIGHT),
      ANALYSIS_WEIGHT > 0
    )
  
  
  total_weight <- sum(
    distribution_data$ANALYSIS_WEIGHT,
    na.rm = TRUE
  )
  
  
  if (total_weight <= 0) {
    
    stop(
      paste0(
        "No positive weight is available for ",
        category_variable,
        "."
      )
    )
  }
  
  
  category_totals <- distribution_data %>%
    
    transmute(
      Category = as.character(
        .data[[category_variable]]
      ),
      
      ANALYSIS_WEIGHT
    ) %>%
    
    group_by(Category) %>%
    
    summarise(
      category_weight = sum(
        ANALYSIS_WEIGHT,
        na.rm = TRUE
      ),
      
      .groups = "drop"
    )
  
  
  tibble(
    Category = category_levels
  ) %>%
    
    left_join(
      category_totals,
      by = "Category"
    ) %>%
    
    mutate(
      category_weight = replace_na(
        category_weight,
        0
      ),
      
      weighted_percentage =
        100 * category_weight / total_weight
    ) %>%
    
    select(
      Category,
      weighted_percentage
    )
}


create_sample_column <- function(
    data,
    sample_name
) {
  
  residence_distribution <-
    calculate_weighted_distribution(
      data = data,
      category_variable = "RURALITY",
      category_levels = residence_levels
    ) %>%
    
    mutate(
      Dimension = "Residence"
    )
  
  
  occupation_distribution <-
    calculate_weighted_distribution(
      data = data,
      category_variable = "OCCUPATION_DETAIL",
      category_levels = occupation_levels
    ) %>%
    
    mutate(
      Dimension = "Occupation"
    )
  
  
  bind_rows(
    residence_distribution,
    occupation_distribution
  ) %>%
    
    mutate(
      Sample = sample_name
    ) %>%
    
    select(
      Dimension,
      Category,
      Sample,
      weighted_percentage
    )
}


# =============================================================
# 6. Table 1: sample composition across the three samples
# =============================================================

sample_composition_long <- bind_rows(
  
  create_sample_column(
    data = full_hhyear_sample,
    sample_name = "Full sample (%)"
  ),
  
  create_sample_column(
    data = final_hhyear_sample,
    sample_name = "Final analytical sample (%)"
  ),
  
  create_sample_column(
    data = sample_2024_households,
    sample_name = "2024 balanced poverty sample (%)"
  )
)


# Rural plus urban must equal 100.
#
# The four occupation categories must separately equal 100.

sample_composition_check <- sample_composition_long %>%
  
  group_by(
    Sample,
    Dimension
  ) %>%
  
  summarise(
    percentage_total = sum(
      weighted_percentage,
      na.rm = TRUE
    ),
    
    .groups = "drop"
  )


if (
  any(
    abs(
      sample_composition_check$percentage_total - 100
    ) > 0.000001
  )
) {
  
  stop(
    "At least one sample-composition distribution does not sum to 100%."
  )
}


sample_comparison_table <- sample_composition_long %>%
  
  mutate(
    Sample = factor(
      Sample,
      levels = sample_levels
    ),
    
    Dimension = factor(
      Dimension,
      levels = c(
        "Residence",
        "Occupation"
      )
    ),
    
    category_order = match(
      Category,
      c(
        residence_levels,
        occupation_levels
      )
    )
  ) %>%
  
  arrange(
    Dimension,
    category_order,
    Sample
  ) %>%
  
  select(
    Dimension,
    Category,
    Sample,
    weighted_percentage
  ) %>%
  
  pivot_wider(
    names_from = Sample,
    values_from = weighted_percentage
  ) %>%
  
  mutate(
    across(
      where(is.numeric),
      ~ round(.x, 1)
    )
  )


# =============================================================
# 7. Function for the 2024 expenditure-poverty tables
#
# The output answers:
#
# Among households in each poverty category, what percentage
# are rural or urban, and what percentage belong to each of
# the four occupation groups?
# =============================================================

create_poverty_composition_table <- function(
    data,
    poverty_definition = c(
      "world_bank",
      "relative_60"
    )
) {
  
  poverty_definition <- match.arg(
    poverty_definition
  )
  
  
  # -----------------------------------------------------------
  # Household annual expenditure and average household weight
  # -----------------------------------------------------------
  
  annual_households <- data %>%
    
    group_by(HH_ID) %>%
    
    summarise(
      RURALITY = first_nonmissing(
        RURALITY
      ),
      
      OCCUPATION_DETAIL = first_nonmissing(
        OCCUPATION_DETAIL
      ),
      
      household_weight = mean(
        WAVE_PERSON_WEIGHT,
        na.rm = TRUE
      ),
      
      annual_expenditure = mean(
        PER_CAPITA_DEFLATED_EXP,
        na.rm = TRUE
      ),
      
      annual_wb_line = mean(
        POVERTY_LINE_MONTHLY,
        na.rm = TRUE
      ),
      
      .groups = "drop"
    )
  
  
  # -----------------------------------------------------------
  # World Bank poverty
  # -----------------------------------------------------------
  
  if (poverty_definition == "world_bank") {
    
    definition_name <-
      "World Bank $3/day expenditure poverty"
    
    
    scored_waves <- data %>%
      
      filter(
        !is.na(POVERTY_LINE_MONTHLY)
      ) %>%
      
      mutate(
        poor_expenditure =
          PER_CAPITA_DEFLATED_EXP <
          POVERTY_LINE_MONTHLY
      )
    
    
    annual_households <- annual_households %>%
      
      filter(
        !is.na(annual_wb_line)
      ) %>%
      
      mutate(
        annual_poor_expenditure =
          annual_expenditure <
          annual_wb_line
      )
    
    
    poverty_line_value <- mean(
      annual_households$annual_wb_line,
      na.rm = TRUE
    )
  }
  
  
  # -----------------------------------------------------------
  # Relative expenditure poverty
  # -----------------------------------------------------------
  
  if (poverty_definition == "relative_60") {
    
    definition_name <-
      "60% weighted-median expenditure poverty"
    
    
    relative_expenditure_line <-
      0.60 * as.numeric(
        Hmisc::wtd.quantile(
          x =
            annual_households$annual_expenditure,
          
          weights =
            annual_households$household_weight,
          
          probs = 0.50,
          normwt = FALSE,
          na.rm = TRUE
        )
      )
    
    
    scored_waves <- data %>%
      
      mutate(
        poor_expenditure =
          PER_CAPITA_DEFLATED_EXP <
          relative_expenditure_line
      )
    
    
    annual_households <- annual_households %>%
      
      mutate(
        annual_poor_expenditure =
          annual_expenditure <
          relative_expenditure_line
      )
    
    
    poverty_line_value <-
      relative_expenditure_line
  }
  
  
  # -----------------------------------------------------------
  # Assign each household to one of the four categories
  # -----------------------------------------------------------
  
  household_exposure <- scored_waves %>%
    
    group_by(HH_ID) %>%
    
    summarise(
      RURALITY = first_nonmissing(
        RURALITY
      ),
      
      OCCUPATION_DETAIL = first_nonmissing(
        OCCUPATION_DETAIL
      ),
      
      household_weight = mean(
        WAVE_PERSON_WEIGHT,
        na.rm = TRUE
      ),
      
      poor_waves_expenditure = sum(
        poor_expenditure,
        na.rm = TRUE
      ),
      
      .groups = "drop"
    ) %>%
    
    left_join(
      annual_households %>%
        select(
          HH_ID,
          annual_poor_expenditure
        ),
      
      by = "HH_ID"
    ) %>%
    
    mutate(
      poverty_category = case_when(
        
        poor_waves_expenditure == 3 ~
          "Always poor",
        
        annual_poor_expenditure == TRUE &
          poor_waves_expenditure %in% c(1, 2) ~
          "Poor annually, but sometimes not poor",
        
        annual_poor_expenditure == FALSE &
          poor_waves_expenditure %in% c(1, 2) ~
          "Not poor annually, but sometimes poor",
        
        poor_waves_expenditure == 0 ~
          "Never poor",
        
        TRUE ~
          NA_character_
      )
    )
  
  
  if (any(is.na(household_exposure$poverty_category))) {
    
    stop(
      paste0(
        definition_name,
        ": at least one household could not be assigned ",
        "to a poverty category."
      )
    )
  }
  
  
  # Add the reference row for the entire 2024 sample.
  
  household_views <- bind_rows(
    
    household_exposure %>%
      mutate(
        display_category = "All households"
      ),
    
    household_exposure %>%
      mutate(
        display_category = poverty_category
      )
  )
  
  
  # -----------------------------------------------------------
  # Calculate composition within each poverty category
  # -----------------------------------------------------------
  
  category_composition <- function(
    input_data,
    category_variable,
    valid_levels
  ) {
    
    subgroup_weights <- input_data %>%
      
      filter(
        !is.na(.data[[category_variable]]),
        .data[[category_variable]] %in% valid_levels,
        !is.na(household_weight),
        household_weight > 0
      ) %>%
      
      transmute(
        display_category,
        
        subgroup = as.character(
          .data[[category_variable]]
        ),
        
        household_weight
      ) %>%
      
      group_by(
        display_category,
        subgroup
      ) %>%
      
      summarise(
        subgroup_weight = sum(
          household_weight,
          na.rm = TRUE
        ),
        
        .groups = "drop"
      )
    
    
    category_totals <- subgroup_weights %>%
      
      group_by(display_category) %>%
      
      summarise(
        category_weight = sum(
          subgroup_weight,
          na.rm = TRUE
        ),
        
        .groups = "drop"
      )
    
    
    expand_grid(
      display_category =
        poverty_category_levels,
      
      subgroup =
        valid_levels
    ) %>%
      
      left_join(
        subgroup_weights,
        by = c(
          "display_category",
          "subgroup"
        )
      ) %>%
      
      left_join(
        category_totals,
        by = "display_category"
      ) %>%
      
      mutate(
        subgroup_weight = replace_na(
          subgroup_weight,
          0
        ),
        
        category_weight = replace_na(
          category_weight,
          0
        ),
        
        weighted_percentage = if_else(
          category_weight > 0,
          
          100 *
            subgroup_weight /
            category_weight,
          
          0
        )
      ) %>%
      
      select(
        display_category,
        subgroup,
        weighted_percentage
      ) %>%
      
      pivot_wider(
        names_from = subgroup,
        values_from = weighted_percentage,
        values_fill = 0
      )
  }
  
  
  residence_composition <- category_composition(
    input_data = household_views,
    category_variable = "RURALITY",
    valid_levels = residence_levels
  )
  
  
  occupation_composition <- category_composition(
    input_data = household_views,
    category_variable = "OCCUPATION_DETAIL",
    valid_levels = occupation_levels
  )
  
  
  final_table_unrounded <- residence_composition %>%
    
    left_join(
      occupation_composition,
      by = "display_category"
    ) %>%
    
    mutate(
      category_order = match(
        display_category,
        poverty_category_levels
      )
    ) %>%
    
    arrange(category_order) %>%
    
    select(
      -category_order
    ) %>%
    
    rename(
      `Poverty category` =
        display_category
    )
  
  
  # Rural and urban must sum to 100.
  #
  # The four occupation columns must separately sum to 100.
  
  validation <- final_table_unrounded %>%
    
    transmute(
      `Poverty category`,
      
      residence_total =
        Rural + Urban,
      
      occupation_total =
        `Non-Agricultural` +
        `Agricultural Labourers` +
        `Organised Farmers` +
        `Small/Marginal Farmers`
    )
  
  
  if (
    any(
      abs(
        validation$residence_total - 100
      ) > 0.000001
    )
  ) {
    
    stop(
      paste0(
        definition_name,
        ": a rural/urban row does not sum to 100%."
      )
    )
  }
  
  
  if (
    any(
      abs(
        validation$occupation_total - 100
      ) > 0.000001
    )
  ) {
    
    stop(
      paste0(
        definition_name,
        ": an occupation row does not sum to 100%."
      )
    )
  }
  
  
  final_table <- final_table_unrounded %>%
    
    mutate(
      across(
        where(is.numeric),
        ~ round(.x, 1)
      )
    )
  
  
  list(
    table = final_table,
    unrounded_table = final_table_unrounded,
    validation = validation,
    poverty_line = poverty_line_value,
    definition = definition_name
  )
}


# =============================================================
# 8. Create the World Bank and relative-poverty tables
# =============================================================

world_bank_results <-
  create_poverty_composition_table(
    data = poverty_2024_base,
    poverty_definition = "world_bank"
  )


relative_results <-
  create_poverty_composition_table(
    data = poverty_2024_base,
    poverty_definition = "relative_60"
  )


world_bank_expenditure_table <-
  world_bank_results$table


relative_expenditure_table <-
  relative_results$table


# =============================================================
# 9. Confirm that the 2024 sample-composition column matches
#    the "All households" row in the poverty tables
# =============================================================

sample_2024_check <- sample_composition_long %>%
  
  filter(
    Sample ==
      "2024 balanced poverty sample (%)"
  ) %>%
  
  select(
    Category,
    weighted_percentage
  )


wb_all_households_check <-
  world_bank_results$unrounded_table %>%
  
  filter(
    `Poverty category` ==
      "All households"
  ) %>%
  
  select(
    all_of(
      c(
        residence_levels,
        occupation_levels
      )
    )
  ) %>%
  
  pivot_longer(
    cols = everything(),
    names_to = "Category",
    values_to = "poverty_table_percentage"
  )


comparison_check <- sample_2024_check %>%
  
  left_join(
    wb_all_households_check,
    by = "Category"
  ) %>%
  
  mutate(
    difference =
      weighted_percentage -
      poverty_table_percentage
  )


if (
  any(
    abs(comparison_check$difference) >
    0.000001
  )
) {
  
  stop(
    paste0(
      "The 2024 sample-composition column does not match ",
      "the All-households row of the World Bank poverty table."
    )
  )
}


# =============================================================
# 10. Display the results
# =============================================================

cat("\n====================================================\n")
cat("SAMPLE COMPOSITION ACROSS ANALYSIS STAGES\n")
cat("====================================================\n")

print(
  sample_comparison_table,
  n = nrow(sample_comparison_table),
  width = Inf
)


cat("\n====================================================\n")
cat("WORLD BANK EXPENDITURE-POVERTY COMPOSITION\n")
cat("====================================================\n")

print(
  world_bank_expenditure_table,
  n = nrow(world_bank_expenditure_table),
  width = Inf
)


cat("\n====================================================\n")
cat("RELATIVE EXPENDITURE-POVERTY COMPOSITION\n")
cat("====================================================\n")

print(
  relative_expenditure_table,
  n = nrow(relative_expenditure_table),
  width = Inf
)


cat("\n====================================================\n")
cat("SAMPLE AND POVERTY-LINE INFORMATION\n")
cat("====================================================\n")

cat(
  "Full-sample HH-years:",
  format(
    nrow(full_hhyear_sample),
    big.mark = ","
  ),
  "\n"
)

cat(
  "Final analytical HH-years:",
  format(
    nrow(final_hhyear_sample),
    big.mark = ","
  ),
  "\n"
)

cat(
  "Households in the 2024 balanced poverty sample:",
  format(
    n_distinct(poverty_2024_base$HH_ID),
    big.mark = ","
  ),
  "\n"
)

cat(
  "Mean 2024 World Bank monthly line:",
  round(
    world_bank_results$poverty_line,
    2
  ),
  "\n"
)

cat(
  "2024 relative expenditure line:",
  round(
    relative_results$poverty_line,
    2
  ),
  "\n"
)


# View(sample_comparison_table)
# View(world_bank_expenditure_table)
# View(relative_expenditure_table)


# =============================================================
# 11. Export the workbook
# =============================================================

output_file <- paste0(
  "sample_composition_and_2024_poverty_",
  format(Sys.Date(), "%Y%m%d"),
  ".xlsx"
)


workbook <- createWorkbook()


header_style <- createStyle(
  textDecoration = "bold",
  border = "Bottom",
  halign = "center",
  valign = "center",
  wrapText = TRUE
)


number_style <- createStyle(
  numFmt = "0.0",
  halign = "center"
)


note_style <- createStyle(
  textDecoration = "italic",
  wrapText = TRUE,
  fontSize = 10
)


write_table_sheet <- function(
    workbook,
    sheet_name,
    table_data,
    note
) {
  
  addWorksheet(
    workbook,
    sheetName = sheet_name,
    gridLines = FALSE
  )
  
  
  writeData(
    workbook,
    sheet = sheet_name,
    x = table_data,
    startRow = 1,
    startCol = 1
  )
  
  
  addStyle(
    workbook,
    sheet = sheet_name,
    style = header_style,
    rows = 1,
    cols = seq_len(
      ncol(table_data)
    ),
    gridExpand = TRUE
  )
  
  
  numeric_columns <- which(
    vapply(
      table_data,
      is.numeric,
      logical(1)
    )
  )
  
  
  if (length(numeric_columns) > 0) {
    
    addStyle(
      workbook,
      sheet = sheet_name,
      style = number_style,
      rows = 2:(nrow(table_data) + 1),
      cols = numeric_columns,
      gridExpand = TRUE
    )
  }
  
  
  freezePane(
    workbook,
    sheet = sheet_name,
    firstRow = TRUE
  )
  
  
  setColWidths(
    workbook,
    sheet = sheet_name,
    cols = seq_len(
      ncol(table_data)
    ),
    widths = "auto"
  )
  
  
  setColWidths(
    workbook,
    sheet = sheet_name,
    cols = 1,
    widths = 20
  )
  
  
  if (ncol(table_data) >= 2) {
    
    setColWidths(
      workbook,
      sheet = sheet_name,
      cols = 2,
      widths = 39
    )
  }
  
  
  if (ncol(table_data) > 2) {
    
    setColWidths(
      workbook,
      sheet = sheet_name,
      cols = 3:ncol(table_data),
      widths = 20
    )
  }
  
  
  note_row <- nrow(table_data) + 3
  
  
  writeData(
    workbook,
    sheet = sheet_name,
    x = note,
    startRow = note_row,
    startCol = 1,
    colNames = FALSE
  )
  
  
  mergeCells(
    workbook,
    sheet = sheet_name,
    cols = 1:ncol(table_data),
    rows = note_row
  )
  
  
  addStyle(
    workbook,
    sheet = sheet_name,
    style = note_style,
    rows = note_row,
    cols = 1:ncol(table_data),
    gridExpand = TRUE
  )
}


write_table_sheet(
  workbook = workbook,
  sheet_name = "1 Sample composition",
  table_data = sample_comparison_table,
  note = paste0(
    "Notes: The full and final analytical samples contain one observation ",
    "per household-year and are weighted using FINAL_HH_WEIGHT. ",
    "The 2024 column uses the balanced waves 31–33 poverty sample and ",
    "each household's average person weight across the three waves. ",
    "Residence and occupation are separate distributions: rural and urban ",
    "sum to 100, and the four occupation groups separately sum to 100."
  )
)


write_table_sheet(
  workbook = workbook,
  sheet_name = "2 WB expenditure",
  table_data = world_bank_expenditure_table,
  note = paste0(
    "Notes: Expenditure poverty is defined using the World Bank $3-per-day ",
    "poverty line. Household poverty exposure is measured across waves 31–33. ",
    "Each household is weighted using its average person weight across the ",
    "three waves. Rural and urban sum to 100 within each row. The four ",
    "occupation groups separately sum to 100 within each row."
  )
)


write_table_sheet(
  workbook = workbook,
  sheet_name = "3 Relative expenditure",
  table_data = relative_expenditure_table,
  note = paste0(
    "Notes: Expenditure poverty is defined as expenditure below 60% of the ",
    "weighted median 2024 annual per-capita expenditure. Each household is ",
    "weighted using its average person weight across waves 31–33. Rural and ",
    "urban sum to 100 within each row. The four occupation groups separately ",
    "sum to 100 within each row."
  )
)


saveWorkbook(
  workbook,
  file = output_file,
  overwrite = TRUE
)


cat(
  "\nWorkbook saved here:\n",
  normalizePath(output_file),
  "\n"
)


##################################################################################################################################
#                                                                                                                                #
#                            4.4 SI Tables S2 and S3: Borrowing regressions (from final_mechanisms.R)                            #
#                      Change: old read_rds line commented out (data already loaded); nothing else changed                       #
#                                                                                                                                #
##################################################################################################################################

# *************************************************************************************************************************
#                                             Mechanisms of Consumption Smmothing
# *************************************************************************************************************************

# *********************************************************
# Final code for mechanisms regression
# *********************************************************

#################################################
#                                               #
#   BORROWING FOR CONSUMPTION REGRESSIONS       #
#                                               #
#################################################



# ------------------------------------------------
# 1. Create household-year regression dataset
# ------------------------------------------------

borrowing_reg_data <- filtered_income_exp_data %>%
  
  mutate(
    
    # Combine every three waves into one panel year
    PANEL_YEAR = case_when(
      WAVE_NO %in% c(25, 26, 27) ~ 2022L,
      WAVE_NO %in% c(28, 29, 30) ~ 2023L,
      WAVE_NO %in% c(31, 32, 33) ~ 2024L,
      WAVE_NO %in% c(34, 35, 36) ~ 2025L,
      TRUE ~ NA_integer_
    ),
    
    # Wave-level borrowing indicator
    BORROWED_FOR_CONS_WAVE = case_when(
      BORR_FOR_CONS_EXP == "Y" ~ 1L,
      BORR_FOR_CONS_EXP == "N" ~ 0L,
      TRUE ~ NA_integer_
    )
  ) %>%
  
  filter(!is.na(PANEL_YEAR)) %>%
  
  group_by(HH_ID, PANEL_YEAR) %>%
  
  # Keep household-years observed in all three waves
  filter(n_distinct(WAVE_NO) == 3) %>%
  
  summarise(
    
    # Consumption volatility
    CONS_CV = sd(
      PER_CAPITA_DEFLATED_EXP,
      na.rm = TRUE
    ) / mean(
      PER_CAPITA_DEFLATED_EXP,
      na.rm = TRUE
    ),
    
    # Income volatility
    INCOME_CV = sd(
      PER_CAPITA_DEFLATED_INC,
      na.rm = TRUE
    ) / mean(
      PER_CAPITA_DEFLATED_INC,
      na.rm = TRUE
    ),
    
    # Poor if average expenditure is below
    # the average monthly poverty line
    POVERTY_STATUS = as.integer(
      mean(
        PER_CAPITA_DEFLATED_EXP,
        na.rm = TRUE
      ) <
        mean(
          POVERTY_LINE_MONTHLY,
          na.rm = TRUE
        )
    ),
    
    # Borrowed if the household borrowed for consumption
    # in at least one of the three waves
    BORROWED_FOR_CONS = case_when(
      
      any(
        BORROWED_FOR_CONS_WAVE == 1L,
        na.rm = TRUE
      ) ~ 1L,
      
      any(!is.na(BORROWED_FOR_CONS_WAVE)) &
        all(
          BORROWED_FOR_CONS_WAVE[
            !is.na(BORROWED_FOR_CONS_WAVE)
          ] == 0L
        ) ~ 0L,
      
      TRUE ~ NA_integer_
    ),
    
    # Household-year weight
    FINAL_HH_WEIGHT = mean(
      FINAL_HH_WEIGHT,
      na.rm = TRUE
    ),
    
    .groups = "drop"
  ) %>%
  
  # Keep complete and valid regression observations
  filter(
    is.finite(CONS_CV),
    is.finite(INCOME_CV),
    !is.na(POVERTY_STATUS),
    !is.na(BORROWED_FOR_CONS),
    is.finite(FINAL_HH_WEIGHT),
    FINAL_HH_WEIGHT > 0
  )


# ------------------------------------------------
# 2. Model 1: No fixed effects
# Household-clustered standard errors
# ------------------------------------------------

model_no_fe <- feols(
  
  CONS_CV ~
    INCOME_CV *
    POVERTY_STATUS *
    BORROWED_FOR_CONS,
  
  data = borrowing_reg_data,
  weights = ~FINAL_HH_WEIGHT,
  cluster = ~HH_ID
)


# ------------------------------------------------
# 3. Model 2: Household and panel-year fixed effects
# Household-clustered standard errors
# ------------------------------------------------

model_fe <- feols(
  
  CONS_CV ~
    INCOME_CV *
    POVERTY_STATUS *
    BORROWED_FOR_CONS |
    HH_ID + PANEL_YEAR,
  
  data = borrowing_reg_data,
  weights = ~FINAL_HH_WEIGHT,
  cluster = ~HH_ID
)


# ------------------------------------------------
# 4. Display regression table
# ------------------------------------------------

etable(
  
  model_no_fe,
  model_fe,
  
  headers = c(
    "No fixed effects",
    "Household and year FE"
  ),
  
  dict = c(
    "INCOME_CV" =
      "Income CV",
    
    "POVERTY_STATUS" =
      "Poor",
    
    "BORROWED_FOR_CONS" =
      "Borrowed for consumption",
    
    "INCOME_CV:POVERTY_STATUS" =
      "Income CV × Poor",
    
    "INCOME_CV:BORROWED_FOR_CONS" =
      "Income CV × Borrowed for consumption",
    
    "POVERTY_STATUS:BORROWED_FOR_CONS" =
      "Poor × Borrowed for consumption",
    
    "INCOME_CV:POVERTY_STATUS:BORROWED_FOR_CONS" =
      "Income CV × Poor × Borrowed for consumption"
  ),
  
  fitstat = ~n + ar2
)


#################################################
#                                               #
#   BORROWING AS OUTCOME REGRESSIONS            #
#                                               #
#################################################



# ------------------------------------------------
# 1. Create household-year regression dataset
# ------------------------------------------------

borrowing_outcome_reg_data <- filtered_income_exp_data %>%
  
  mutate(
    
    # Combine every three waves into one panel year
    PANEL_YEAR = case_when(
      WAVE_NO %in% c(25, 26, 27) ~ 2022L,
      WAVE_NO %in% c(28, 29, 30) ~ 2023L,
      WAVE_NO %in% c(31, 32, 33) ~ 2024L,
      WAVE_NO %in% c(34, 35, 36) ~ 2025L,
      TRUE ~ NA_integer_
    ),
    
    # Wave-level borrowing indicator
    BORROWED_FOR_CONS_WAVE = case_when(
      BORR_FOR_CONS_EXP == "Y" ~ 1L,
      BORR_FOR_CONS_EXP == "N" ~ 0L,
      TRUE ~ NA_integer_
    )
  ) %>%
  
  filter(!is.na(PANEL_YEAR)) %>%
  
  group_by(HH_ID, PANEL_YEAR) %>%
  
  # Keep household-years observed in all three waves
  filter(n_distinct(WAVE_NO) == 3) %>%
  
  summarise(
    
    # Income volatility across the three waves
    INCOME_CV = sd(
      PER_CAPITA_DEFLATED_INC,
      na.rm = TRUE
    ) / mean(
      PER_CAPITA_DEFLATED_INC,
      na.rm = TRUE
    ),
    
    # Poor if average expenditure is below
    # the average monthly poverty line
    POVERTY_STATUS = as.integer(
      mean(
        PER_CAPITA_DEFLATED_EXP,
        na.rm = TRUE
      ) <
        mean(
          POVERTY_LINE_MONTHLY,
          na.rm = TRUE
        )
    ),
    
    # Borrowed if the household borrowed for consumption
    # in at least one of the three waves
    BORROWED_FOR_CONS = case_when(
      
      any(
        BORROWED_FOR_CONS_WAVE == 1L,
        na.rm = TRUE
      ) ~ 1L,
      
      any(!is.na(BORROWED_FOR_CONS_WAVE)) &&
        all(
          BORROWED_FOR_CONS_WAVE[
            !is.na(BORROWED_FOR_CONS_WAVE)
          ] == 0L
        ) ~ 0L,
      
      TRUE ~ NA_integer_
    ),
    
    # Household-year weight
    FINAL_HH_WEIGHT = mean(
      FINAL_HH_WEIGHT,
      na.rm = TRUE
    ),
    
    .groups = "drop"
  ) %>%
  
  # Keep complete and valid regression observations
  filter(
    is.finite(INCOME_CV),
    !is.na(POVERTY_STATUS),
    !is.na(BORROWED_FOR_CONS),
    is.finite(FINAL_HH_WEIGHT),
    FINAL_HH_WEIGHT > 0
  )


# ------------------------------------------------
# 2. Model 1: Linear probability model
# No fixed effects
# ------------------------------------------------

model_borrow_no_fe <- feols(
  
  BORROWED_FOR_CONS ~
    INCOME_CV *
    POVERTY_STATUS,
  
  data = borrowing_outcome_reg_data,
  weights = ~FINAL_HH_WEIGHT,
  cluster = ~HH_ID
)


# ------------------------------------------------
# 3. Model 2: Linear probability model
# Household and panel-year fixed effects
# ------------------------------------------------

model_borrow_fe <- feols(
  
  BORROWED_FOR_CONS ~
    INCOME_CV *
    POVERTY_STATUS |
    HH_ID + PANEL_YEAR,
  
  data = borrowing_outcome_reg_data,
  weights = ~FINAL_HH_WEIGHT,
  cluster = ~HH_ID
)


# ------------------------------------------------
# 4. Display regression table
# ------------------------------------------------

etable(
  
  model_borrow_no_fe,
  model_borrow_fe,
  
  headers = c(
    "No fixed effects",
    "Household and year FE"
  ),
  
  dict = c(
    "INCOME_CV" =
      "Income CV",
    
    "POVERTY_STATUS" =
      "Poor",
    
    "INCOME_CV:POVERTY_STATUS" =
      "Income CV × Poor"
  ),
  
  fitstat = ~n + ar2
)


##################################################################################################################################
#                                                                                                                                #
#                    4.5 SI Figures S6-S8: Robustness using all months, untrimmed (from final_add_appendix.R)                    #
#                 Change: runs on the untrimmed all-month data (final_merged_data_all_months, built in Part 1);                  #
#                        final_merged_data is restored afterwards. The appendix code itself is unchanged.                        #
#                                                                                                                                #
##################################################################################################################################

# final_add_appendix.R expects final_merged_data to be the all-month data BEFORE trimming.
# By this point final_merged_data has been trimmed, so swap in the untrimmed copy for this section.
final_merged_data_trimmed <- final_merged_data
final_merged_data <- final_merged_data_all_months

# *******************************************************************************
#     Additional Appendix for the final draft of the PNAS paper
# *******************************************************************************

# Figure 2 and A2 + mean income CV
#################################################
#                                               #
#   Sensitivity: occupation CV plots            #
#   Full all-month data, no trimming            #
#                                               #
#################################################


final_merged_data <- final_merged_data %>%
  mutate(
    ALL_MONTH_PERSON_WEIGHT =
      R_HH_WGT_FOR_COUNTRY_MS * HH_SIZE
  )

# ------------------------------------------------
# Build occupation-level HH-year CV summary
# using all available months
# ------------------------------------------------

agri_occ_summary_all_months_untrimmed <- final_merged_data %>%
  
  mutate(
    
    PANEL_YEAR = case_when(
      WAVE_NO %in% c(25, 26, 27) ~ 2022,
      WAVE_NO %in% c(28, 29, 30) ~ 2023,
      WAVE_NO %in% c(31, 32, 33) ~ 2024,
      WAVE_NO %in% c(34, 35, 36) ~ 2025,
      TRUE ~ NA_real_
    ),
    
    AGRI_GROUP = case_when(
      OCCUPATION_GROUP %in% c(
        "Agricultural Labourers",
        "Organised Farmers",
        "Small/Marginal Farmers"
      ) ~ "Agricultural HH",
      TRUE ~ "Non-agricultural HH"
    )
  ) %>%
  
  filter(
    !is.na(PANEL_YEAR),
    !is.na(AGRI_GROUP),
    !is.na(OCCUPATION_GROUP),
    !is.na(PER_CAPITA_DEFLATED_EXP),
    !is.na(PER_CAPITA_DEFLATED_INC),
    !is.na(ALL_MONTH_PERSON_WEIGHT),
    ALL_MONTH_PERSON_WEIGHT > 0
  ) %>%
  
  group_by(
    HH_ID,
    PANEL_YEAR,
    AGRI_GROUP,
    OCCUPATION_GROUP
  ) %>%
  
  summarise(
    
    n_months =
      n_distinct(MONTH_DATE),
    
    hh_year_person_weight =
      mean(ALL_MONTH_PERSON_WEIGHT, na.rm = TRUE),
    
    mean_exp =
      mean(PER_CAPITA_DEFLATED_EXP, na.rm = TRUE),
    
    cv_inc =
      sd(PER_CAPITA_DEFLATED_INC, na.rm = TRUE) /
      mean(PER_CAPITA_DEFLATED_INC, na.rm = TRUE),
    
    cv_exp =
      sd(PER_CAPITA_DEFLATED_EXP, na.rm = TRUE) /
      mean(PER_CAPITA_DEFLATED_EXP, na.rm = TRUE),
    
    .groups = "drop"
  ) %>%
  
  filter(
    n_months >= 3,
    mean_exp > 0,
    hh_year_person_weight > 0,
    is.finite(cv_inc),
    is.finite(cv_exp)
  ) %>%
  
  group_by(
    AGRI_GROUP,
    OCCUPATION_GROUP
  ) %>%
  
  summarise(
    
    n =
      n(),
    
    weighted_n =
      sum(hh_year_person_weight, na.rm = TRUE),
    
    mean_cv_inc =
      weighted.mean(
        cv_inc,
        hh_year_person_weight,
        na.rm = TRUE
      ),
    
    median_cv_inc =
      as.numeric(
        Hmisc::wtd.quantile(
          cv_inc,
          weights = hh_year_person_weight,
          probs = 0.5,
          na.rm = TRUE
        )
      ),
    
    mean_cv_exp =
      weighted.mean(
        cv_exp,
        hh_year_person_weight,
        na.rm = TRUE
      ),
    
    median_cv_exp =
      as.numeric(
        Hmisc::wtd.quantile(
          cv_exp,
          weights = hh_year_person_weight,
          probs = 0.5,
          na.rm = TRUE
        )
      ),
    
    cv_gap_inc_minus_exp =
      mean_cv_inc - mean_cv_exp,
    
    mean_log_exp =
      weighted.mean(
        log(mean_exp),
        hh_year_person_weight,
        na.rm = TRUE
      ),
    
    median_exp =
      as.numeric(
        Hmisc::wtd.quantile(
          mean_exp,
          weights = hh_year_person_weight,
          probs = 0.5,
          na.rm = TRUE
        )
      ),
    
    .groups = "drop"
  ) %>%
  
  arrange(
    median_exp
  )

print(agri_occ_summary_all_months_untrimmed)


# ------------------------------------------------
# Graph 1: Mean income CV by occupation group
# Full all-month data, no trimming
# ------------------------------------------------

occupation_rank_plot_data_all_months <- agri_occ_summary_all_months_untrimmed %>%
  arrange(median_exp) %>%
  mutate(
    occupation_label = paste0(
      OCCUPATION_GROUP,
      " | median exp: ",
      round(median_exp, 0)
    ),
    occupation_label = factor(
      occupation_label,
      levels = occupation_label
    )
  )

occupation_mean_cv_plot_all_months <- ggplot(
  occupation_rank_plot_data_all_months,
  aes(
    x = mean_cv_inc,
    y = occupation_label,
    color = AGRI_GROUP,
    size = weighted_n
  )
) +
  geom_point(alpha = 0.85) +
  labs(
    title = "Mean Income CV by Occupation Group",
    subtitle = "All available months; no trimming; occupation groups ordered by median monthly per-capita expenditure",
    x = "Mean income coefficient of variation",
    y = "",
    color = "Agricultural status",
    size = "Weighted sample"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(hjust = 0.5),
    plot.subtitle = element_text(hjust = 0.5),
    legend.position = "right",
    axis.text.y = element_text(size = 8)
  )

print(occupation_mean_cv_plot_all_months)

ggsave(
  "Sensitivity_allMonths_untrimmed_meanIncomeCV_by_occupation_ranked_medianExp.png",
  occupation_mean_cv_plot_all_months,
  width = 12,
  height = 9,
  dpi = 300
)

# ------------------------------------------------
# Graph 2: Median income CV by occupation group
# Full all-month data, no trimming
# ------------------------------------------------

occupation_median_cv_plot_all_months <- ggplot(
  occupation_rank_plot_data_all_months,
  aes(
    x = median_cv_inc,
    y = occupation_label,
    color = AGRI_GROUP,
    size = weighted_n
  )
) +
  geom_point(alpha = 0.85) +
  labs(
    title = "Median Income CV by Occupation Group",
    subtitle = "All available months; no trimming; occupation groups ordered by median monthly per-capita expenditure",
    x = "Median income coefficient of variation",
    y = "",
    color = "Agricultural status",
    size = "Weighted sample"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(hjust = 0.5),
    plot.subtitle = element_text(hjust = 0.5),
    legend.position = "right",
    axis.text.y = element_text(size = 8)
  )

print(occupation_median_cv_plot_all_months)

ggsave(
  "Sensitivity_allMonths_untrimmed_medianIncomeCV_by_occupation_ranked_medianExp.png",
  occupation_median_cv_plot_all_months,
  width = 12,
  height = 9,
  dpi = 300
)

# ------------------------------------------------
# Graph 3: Mean income CV minus expenditure CV
# Full all-month data, no trimming
# ------------------------------------------------

occupation_gap_plot_all_months <- ggplot(
  occupation_rank_plot_data_all_months,
  aes(
    x = cv_gap_inc_minus_exp,
    y = occupation_label,
    color = AGRI_GROUP,
    size = weighted_n
  )
) +
  geom_point(alpha = 0.85) +
  geom_vline(
    xintercept = 0,
    linetype = "dashed",
    color = "grey50"
  ) +
  labs(
    title = "Mean Income CV − Expenditure CV by Occupation Group",
    subtitle = "All available months; no trimming; occupation groups ordered by median monthly per-capita expenditure",
    x = "Mean (Income CV − Expenditure CV)",
    y = "",
    color = "Agricultural status",
    size = "Weighted sample"
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(hjust = 0.5),
    plot.subtitle = element_text(hjust = 0.5),
    legend.position = "right",
    axis.text.y = element_text(size = 8)
  )

print(occupation_gap_plot_all_months)

ggsave(
  "Sensitivity_allMonths_untrimmed_CVGap_IncomeMinusExp_by_occupation_ranked_medianExp.png",
  occupation_gap_plot_all_months,
  width = 12,
  height = 9,
  dpi = 300
)

# Figure 3
#################################################
#                                               #
#   Sensitivity Figure: CV curves using         #
#   all months, untrimmed data, with weights    #
#                                               #
#################################################


# ------------------------------------------------
# 1. Prepare all-month untrimmed data
# ------------------------------------------------
# Run this only after final_merged_data has:
# - CPI merged
# - deflated variables created
# - HH_SIZE created
# - per-capita variables created
#
# But BEFORE the 1% trimming section.


# ------------------------------------------------
# 2. Collapse all monthly observations to HH-year
# ------------------------------------------------
# Each row below is one household-year.
# Unlike the original graph, this uses all available months,
# not only the anchor months.
#
# We keep HH-years with at least 3 observed months.

cv_hhyear_all_months_untrimmed <- final_merged_data %>%
  
  mutate(
    
    PANEL_YEAR = case_when(
      WAVE_NO %in% c(25, 26, 27) ~ 2022,
      WAVE_NO %in% c(28, 29, 30) ~ 2023,
      WAVE_NO %in% c(31, 32, 33) ~ 2024,
      WAVE_NO %in% c(34, 35, 36) ~ 2025,
      TRUE ~ NA_real_
    ),
    
    AGRI_GROUP = case_when(
      OCCUPATION_GROUP %in% c(
        "Agricultural Labourers",
        "Organised Farmers",
        "Small/Marginal Farmers"
      ) ~ "Agricultural HH",
      TRUE ~ "Non-agricultural HH"
    )
  ) %>%
  
  filter(
    !is.na(PANEL_YEAR),
    !is.na(AGRI_GROUP),
    !is.na(HH_ID),
    !is.na(WAVE_NO),
    !is.na(MONTH_DATE),
    !is.na(PER_CAPITA_DEFLATED_EXP),
    !is.na(PER_CAPITA_DEFLATED_INC),
    !is.na(PER_CAPITA_DEFLATED_FOOD_EXP),
    !is.na(ALL_MONTH_PERSON_WEIGHT),
    ALL_MONTH_PERSON_WEIGHT > 0,
    PER_CAPITA_DEFLATED_EXP > 0,
    PER_CAPITA_DEFLATED_INC > 0,
    PER_CAPITA_DEFLATED_FOOD_EXP > 0
  ) %>%
  
  group_by(
    HH_ID,
    PANEL_YEAR,
    AGRI_GROUP
  ) %>%
  
  summarise(
    
    n_months =
      n_distinct(MONTH_DATE),
    
    hh_year_person_weight =
      mean(ALL_MONTH_PERSON_WEIGHT, na.rm = TRUE),
    
    mean_exp =
      mean(PER_CAPITA_DEFLATED_EXP, na.rm = TRUE),
    
    cv_inc =
      sd(PER_CAPITA_DEFLATED_INC, na.rm = TRUE) /
      mean(PER_CAPITA_DEFLATED_INC, na.rm = TRUE),
    
    cv_exp =
      sd(PER_CAPITA_DEFLATED_EXP, na.rm = TRUE) /
      mean(PER_CAPITA_DEFLATED_EXP, na.rm = TRUE),
    
    cv_food_exp =
      sd(PER_CAPITA_DEFLATED_FOOD_EXP, na.rm = TRUE) /
      mean(PER_CAPITA_DEFLATED_FOOD_EXP, na.rm = TRUE),
    
    .groups = "drop"
  ) %>%
  
  filter(
    n_months >= 3,
    mean_exp > 0,
    !is.na(hh_year_person_weight),
    hh_year_person_weight > 0,
    is.finite(cv_inc),
    is.finite(cv_exp),
    is.finite(cv_food_exp),
    cv_inc >= 0,
    cv_exp >= 0,
    cv_food_exp >= 0
  )


# ------------------------------------------------
# 3. Prepare data for faceted plot
# ------------------------------------------------

cv_plot_data_all_months_untrimmed <- cv_hhyear_all_months_untrimmed %>%
  
  select(
    HH_ID,
    PANEL_YEAR,
    AGRI_GROUP,
    hh_year_person_weight,
    mean_exp,
    cv_inc,
    cv_exp,
    cv_food_exp
  ) %>%
  
  pivot_longer(
    cols = c(
      cv_inc,
      cv_exp,
      cv_food_exp
    ),
    names_to = "measure",
    values_to = "cv"
  ) %>%
  
  mutate(
    
    measure = case_when(
      measure == "cv_inc" ~ "Income CV",
      measure == "cv_exp" ~ "Expenditure CV",
      measure == "cv_food_exp" ~ "Food Expenditure CV",
      TRUE ~ NA_character_
    ),
    
    measure = factor(
      measure,
      levels = c(
        "Income CV",
        "Expenditure CV",
        "Food Expenditure CV"
      )
    )
  ) %>%
  
  filter(
    !is.na(measure),
    !is.na(cv),
    cv >= 0,
    !is.na(mean_exp),
    mean_exp > 0
  )


# ------------------------------------------------
# 4. Poverty line for visual reference only
# ------------------------------------------------
# This does NOT classify households as poor/rich.
# It only draws the same vertical dashed reference line.

rel_exp_poverty_line_all_months_untrimmed <-
  0.6 * as.numeric(
    Hmisc::wtd.quantile(
      final_merged_data$PER_CAPITA_DEFLATED_EXP,
      weights = final_merged_data$ALL_MONTH_PERSON_WEIGHT,
      probs = 0.5,
      na.rm = TRUE
    )
  )


# ------------------------------------------------
# 5. Plot: income, expenditure, and food CV
#    using all months, untrimmed data
# ------------------------------------------------

plot_cv_income_exp_food_all_months_untrimmed <- ggplot(
  cv_plot_data_all_months_untrimmed,
  aes(
    x = log(mean_exp),
    y = cv,
    weight = hh_year_person_weight,
    color = AGRI_GROUP
  )
) +
  
  geom_smooth(
    se = FALSE,
    linewidth = 0.8
  ) +
  
  geom_vline(
    xintercept = log(rel_exp_poverty_line_all_months_untrimmed),
    linetype = "dashed",
    color = "darkred",
    linewidth = 0.9
  ) +
  
  coord_cartesian(
    xlim = c(NA, 10),
    ylim = c(NA, 1)
  ) +
  
  facet_wrap(
    ~measure,
    nrow = 1
  ) +
  
  labs(
    title = "Household-Year Income, Expenditure, and Food Expenditure CV",
    subtitle = "All available months; untrimmed data; agricultural vs non-agricultural households",
    x = "Log Mean Monthly Per-Capita Expenditure",
    y = "Coefficient of Variation",
    color = NULL
  ) +
  
  theme_minimal() +
  
  theme(
    plot.title = element_text(hjust = 0.5),
    plot.subtitle = element_text(hjust = 0.5),
    strip.text = element_text(face = "bold"),
    legend.position = "bottom",
    panel.spacing = unit(2, "lines"),
    panel.border = element_rect(
      color = "grey40",
      fill = NA,
      linewidth = 0.8
    )
  )

print(plot_cv_income_exp_food_all_months_untrimmed)


# ------------------------------------------------
# 6. Save
# ------------------------------------------------

ggsave(
  "Sensitivity_allMonths_untrimmed_cv_income_exp_food_weighted_HHyear_Agri_vs_nonagri.png",
  plot = plot_cv_income_exp_food_all_months_untrimmed,
  width = 15,
  height = 5,
  dpi = 300
)

# Figure 1
#################################################
#                                               #
#   Four-panel scatterplot:                     #
#   Expenditure CV vs Income CV                 #
#   All months, untrimmed final_merged_data     #
#   HH-years with at least 3 observed months    #
#   With smoother                               #
#                                               #
#################################################


# ------------------------------------------------
# Build HH-year data
# ------------------------------------------------
# Each row after summarise() is one household-year.
#
# This uses final_merged_data directly.
# It assumes final_merged_data is the all-month, untrimmed data.
#
# We keep HH-years with at least 3 observed months.
#
# Agricultural households are split into:
#   1. Agricultural Labourers
#   2. Organised Farmers
#   3. Small/Marginal Farmers
#
# Everyone else is grouped as:
#   4. Non-agricultural HH
# ------------------------------------------------

four_panel_cv_scatter_data <- final_merged_data %>%
  
  mutate(
    
    # Create panel year from wave number
    PANEL_YEAR = case_when(
      WAVE_NO %in% c(25, 26, 27) ~ 2022,
      WAVE_NO %in% c(28, 29, 30) ~ 2023,
      WAVE_NO %in% c(31, 32, 33) ~ 2024,
      WAVE_NO %in% c(34, 35, 36) ~ 2025,
      TRUE ~ NA_real_
    ),
    
    # Create four-category household type
    HH_TYPE_4PANEL = case_when(
      OCCUPATION_GROUP == "Agricultural Labourers" ~
        "Agricultural Labourers",
      
      OCCUPATION_GROUP == "Organised Farmers" ~
        "Organised Farmers",
      
      OCCUPATION_GROUP == "Small/Marginal Farmers" ~
        "Small/Marginal Farmers",
      
      !OCCUPATION_GROUP %in% c(
        "Agricultural Labourers",
        "Organised Farmers",
        "Small/Marginal Farmers"
      ) ~
        "Non-agricultural HH",
      
      TRUE ~ NA_character_
    )
  ) %>%
  
  filter(
    !is.na(PANEL_YEAR),
    !is.na(HH_TYPE_4PANEL),
    !is.na(HH_ID),
    !is.na(MONTH_DATE),
    !is.na(PER_CAPITA_DEFLATED_EXP),
    !is.na(PER_CAPITA_DEFLATED_INC),
    !is.na(ALL_MONTH_PERSON_WEIGHT),
    ALL_MONTH_PERSON_WEIGHT > 0,
    PER_CAPITA_DEFLATED_EXP > 0,
    PER_CAPITA_DEFLATED_INC > 0
  ) %>%
  
  group_by(
    HH_ID,
    PANEL_YEAR,
    HH_TYPE_4PANEL
  ) %>%
  
  summarise(
    
    # Number of observed months in the HH-year
    n_months =
      n_distinct(MONTH_DATE),
    
    # HH-year person weight
    hh_year_person_weight =
      mean(ALL_MONTH_PERSON_WEIGHT, na.rm = TRUE),
    
    # Income CV within HH-year
    cv_inc =
      sd(PER_CAPITA_DEFLATED_INC, na.rm = TRUE) /
      mean(PER_CAPITA_DEFLATED_INC, na.rm = TRUE),
    
    # Expenditure CV within HH-year
    cv_exp =
      sd(PER_CAPITA_DEFLATED_EXP, na.rm = TRUE) /
      mean(PER_CAPITA_DEFLATED_EXP, na.rm = TRUE),
    
    .groups = "drop"
  ) %>%
  
  filter(
    n_months >= 3,
    hh_year_person_weight > 0,
    is.finite(cv_inc),
    is.finite(cv_exp),
    cv_inc >= 0,
    cv_exp >= 0
  ) %>%
  
  mutate(
    
    # Force desired panel order:
    # top-left: Agricultural Labourers
    # top-right: Organised Farmers
    # bottom-left: Small/Marginal Farmers
    # bottom-right: Non-agricultural HH
    HH_TYPE_4PANEL = factor(
      HH_TYPE_4PANEL,
      levels = c(
        "Agricultural Labourers",
        "Organised Farmers",
        "Small/Marginal Farmers",
        "Non-agricultural HH"
      )
    )
  )


# ------------------------------------------------
# Four-panel scatterplot
# ------------------------------------------------
# x-axis: Income CV
# y-axis: Expenditure CV
#
# The dashed 45-degree line marks where:
# income CV = expenditure CV
#
# Points below the line:
# income CV is higher than expenditure CV.
#
# Points above the line:
# expenditure CV is higher than income CV.
# ------------------------------------------------


four_panel_cv_scatter_plot <- ggplot(
  four_panel_cv_scatter_data,
  aes(
    x = cv_inc,
    y = cv_exp,
    color = HH_TYPE_4PANEL
  )
) +
  geom_jitter(
    width = 0.015,
    height = 0.015,
    alpha = 0.12,
    size = 0.6
  ) +
  geom_smooth(
    aes(weight = hh_year_person_weight),
    method = "lm",
    formula = y ~ x,
    se = FALSE,
    color = "black",
    linewidth = 0.9
  ) +
  geom_abline(
    intercept = 0,
    slope = 1,
    linetype = "dashed",
    linewidth = 0.7,
    color = "grey40"
  ) +
  facet_wrap(
    ~HH_TYPE_4PANEL,
    nrow = 2
  ) +
  scale_color_manual(
    values = c(
      "Agricultural Labourers" = "#E76F51",
      "Organised Farmers" = "#2A9D8F",
      "Small/Marginal Farmers" = "#457B9D",
      "Non-agricultural HH" = "#6C757D"
    )
  ) +
  coord_cartesian(
    xlim = c(0, 1.5),
    ylim = c(0, 1.5)
  ) +
  labs(
    x = "Income coefficient of variation",
    y = "Expenditure coefficient of variation",
    color= NULL
  ) +
  theme_minimal() +
  theme(
    plot.title = element_text(hjust = 0.5),
    plot.subtitle = element_text(hjust = 0.5),
    strip.text = element_text(face = "bold"),
    legend.position = "bottom",
    panel.border = element_rect(
      colour = "darkgrey",
      fill = NA,
      linewidth = 0.8
    )
  )

print(four_panel_cv_scatter_plot)

ggsave(
  "Sensitivity_allMonths_untrimmed_fourPanel_expCV_vs_incomeCV_colored.png",
  four_panel_cv_scatter_plot,
  width = 11,
  height = 8,
  dpi = 300
)

# Restore the trimmed data
final_merged_data <- final_merged_data_trimmed
rm(final_merged_data_trimmed)


##################################################################################################################################
#                                                                                                                                #
#                4.6 SI Table S4: Poverty exposure across observed household-waves, 2024 (from final_timecount.R)                #
#               Change: weights and annual poverty status aligned with Table 1 (2.5) and 3.4; View() commented out               #
#                                                                                                                                #
##################################################################################################################################

#################################################
#                                               #
#   TASK: 2024 poverty exposure table           #
#   Share of observed household-waves poor      #
#   Income first, then expenditure              #
#                                               #
#################################################

# Question:
#
# For 2024, using waves 31, 32, and 33, how much of observed
# household-wave time is spent in poverty?
#
# Interpretation:
#
# Each row is a subgroup.
# Each household-wave is one observed anchored wave for a household.
# The final share is:
#
#   weighted poor household-waves / weighted household-waves
#
# Example:
# If agricultural households have 84,564 observed household-waves
# and 40% are income-poor, then agricultural households spend about
# 40% of their observed 2024 wave-time in income poverty.
#
# This is a timecount / exposure measure, not just a headcount.


# Before running the code, we check that all variables exist
#############################################################################
# Check required variables exist [All values were returned as TRUE]
#############################################################################

vars_needed <- c(
  
  "HH_ID",
  "WAVE_NO",
  "R_HH_WGT_FOR_COUNTRY_MS",
  "HH_SIZE",
  "PER_CAPITA_DEFLATED_INC",
  "PER_CAPITA_DEFLATED_EXP",
  "POVERTY_LINE_MONTHLY",
  "OCCUPATION_GROUP"
  
)

data.frame(
  variable = vars_needed,
  exists = vars_needed %in% colnames(filtered_income_exp_data)
)

# ------------------------------------------------
# 1. Build 2024 base
# ------------------------------------------------

poverty_exposure_2024_base <- filtered_income_exp_data %>%
  
  mutate(
    
    PANEL_YEAR = case_when(
      WAVE_NO %in% c(25, 26, 27) ~ 2022,
      WAVE_NO %in% c(28, 29, 30) ~ 2023,
      WAVE_NO %in% c(31, 32, 33) ~ 2024,
      WAVE_NO %in% c(34, 35, 36) ~ 2025,
      TRUE ~ NA_real_
    ),
    
    AGRI_GROUP = case_when(
      OCCUPATION_GROUP %in% c(
        "Agricultural Labourers",
        "Organised Farmers",
        "Small/Marginal Farmers"
      ) ~ "Agricultural HH",
      
      !is.na(OCCUPATION_GROUP) ~ "Non-agricultural HH",
      
      TRUE ~ NA_character_
    )
    
  ) %>%
  
  # Same 2024 sample and weights as Table 1 (2.5) and section 3.4:
  # wave-specific person weight, and annual poverty status from the household's 2024 average.
  filter(
    PANEL_YEAR == 2024,
    WAVE_NO %in% c(31, 32, 33),
    !is.na(HH_ID),
    !is.na(OCCUPATION_GROUP),
    !is.na(PER_CAPITA_DEFLATED_INC),
    !is.na(PER_CAPITA_DEFLATED_EXP),
    !is.na(R_HH_WGT_FOR_COUNTRY_MS),
    R_HH_WGT_FOR_COUNTRY_MS > 0,
    !is.na(HH_SIZE),
    HH_SIZE > 0,
    !is.na(POVERTY_LINE_MONTHLY)
  ) %>%
  group_by(HH_ID) %>%
  filter(n_distinct(WAVE_NO) == 3) %>%
  mutate(
    WAVE_PERSON_WEIGHT = R_HH_WGT_FOR_COUNTRY_MS * HH_SIZE,
    POOR_INCOME = PER_CAPITA_DEFLATED_INC < POVERTY_LINE_MONTHLY,
    POOR_EXPENDITURE = PER_CAPITA_DEFLATED_EXP < POVERTY_LINE_MONTHLY,
    AVG_POOR_INCOME_2024 = mean(PER_CAPITA_DEFLATED_INC) < mean(POVERTY_LINE_MONTHLY),
    AVG_POOR_EXPENDITURE_2024 = mean(PER_CAPITA_DEFLATED_EXP) < mean(POVERTY_LINE_MONTHLY)
  ) %>%
  ungroup()


# ------------------------------------------------
# 2. Helper function for one subgroup table
# ------------------------------------------------

make_exposure_rows <- function(df, poverty_var, poverty_label) {
  
  bind_rows(
    
    # Overall
    df %>%
      mutate(Subgroup = "Overall"),
    
    # Annual poverty status
    df %>%
      mutate(
        Subgroup = case_when(
          poverty_var == "POOR_INCOME" & AVG_POOR_INCOME_2024 == TRUE ~ "Poor annually",
          poverty_var == "POOR_INCOME" & AVG_POOR_INCOME_2024 == FALSE ~ "Non-poor annually",
          
          poverty_var == "POOR_EXPENDITURE" & AVG_POOR_EXPENDITURE_2024 == TRUE ~ "Poor annually",
          poverty_var == "POOR_EXPENDITURE" & AVG_POOR_EXPENDITURE_2024 == FALSE ~ "Non-poor annually",
          
          TRUE ~ NA_character_
        )
      ) %>%
      filter(!is.na(Subgroup)),
    
    # Agricultural / non-agricultural
    df %>%
      mutate(Subgroup = AGRI_GROUP) %>%
      filter(!is.na(Subgroup)),
    
    # Three agricultural subgroups
    df %>%
      filter(
        OCCUPATION_GROUP %in% c(
          "Agricultural Labourers",
          "Organised Farmers",
          "Small/Marginal Farmers"
        )
      ) %>%
      mutate(Subgroup = OCCUPATION_GROUP)
    
  ) %>%
    
    group_by(Subgroup) %>%
    
    summarise(
      
      `Poverty measure` = poverty_label,
      
      `Number of Households` =
        n_distinct(HH_ID),
      
      `Number of Household-Wave Observations` =
        n(),
      
      `Weighted Household-Wave Population` =
        sum(WAVE_PERSON_WEIGHT, na.rm = TRUE),
      
      `Weighted Poor Household-Wave Population` =
        sum(WAVE_PERSON_WEIGHT * .data[[poverty_var]], na.rm = TRUE),
      
      `Share of Observed Household-Waves Experiencing Poverty (%)` =
        100 * `Weighted Poor Household-Wave Population` /
        `Weighted Household-Wave Population`,
      
      .groups = "drop"
      
    )
}


# ------------------------------------------------
# 3. Create income and expenditure tables
# ------------------------------------------------

income_exposure_2024 <- make_exposure_rows(
  df = poverty_exposure_2024_base,
  poverty_var = "POOR_INCOME",
  poverty_label = "Income poverty"
)

expenditure_exposure_2024 <- make_exposure_rows(
  df = poverty_exposure_2024_base,
  poverty_var = "POOR_EXPENDITURE",
  poverty_label = "Expenditure poverty"
)


# ------------------------------------------------
# 4. Force exact row order
# ------------------------------------------------

row_order <- c(
  "Overall",
  "Poor annually",
  "Non-poor annually",
  "Agricultural HH",
  "Non-agricultural HH",
  "Agricultural Labourers",
  "Organised Farmers",
  "Small/Marginal Farmers"
)

poverty_exposure_2024_table <- bind_rows(
  income_exposure_2024,
  expenditure_exposure_2024
) %>%
  
  mutate(
    Subgroup = factor(Subgroup, levels = row_order),
    `Poverty measure` = factor(
      `Poverty measure`,
      levels = c("Income poverty", "Expenditure poverty")
    )
  ) %>%
  
  arrange(`Poverty measure`, Subgroup) %>%
  
  mutate(
    Subgroup = as.character(Subgroup),
    `Poverty measure` = as.character(`Poverty measure`)
  )


# ------------------------------------------------
# 5. View table
# ------------------------------------------------

print(poverty_exposure_2024_table)


# ------------------------------------------------
# 6. Export to Excel
# ------------------------------------------------

write.xlsx(
  poverty_exposure_2024_table,
  file = "SI_poverty_exposure_household_waves_2024.xlsx",
  overwrite = TRUE
)
