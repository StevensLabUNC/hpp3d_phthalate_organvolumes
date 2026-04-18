library(tidyverse)

source("scripts\\99_utils\\config.R")

raw_data_path <- Sys.getenv("RAW_DATA")

misc <- c("Record", "ga_us", "visit", "BWGA_zscore", "SGA", "LGA", "fgr_nb")

default_visit4_ga <- 147

data <- read_csv(raw_data_path) %>% 
  select(any_of(c(misc, demographics, all_exposures, raw_biometrics, raw_outcomes))) %>% 
  filter(visit %in% c(1, 4, 5, 7))


# ------------------------------------------------------------------------------
# Derived continuous variables
# ------------------------------------------------------------------------------

data <- data %>% 
  group_by(Record) %>% 
  mutate(
    ga_sq = ga_us^2,
    visit4ga = ga_us[visit == 4][1],
    visit4ga = ifelse(is.na(visit4ga), default_visit4_ga, visit4ga),
    spl1 = ga_us,
    spl2 = pmax(0, ga_us - visit4ga),
    hpp3d_brain_liver = hpp3d_rot30_brain_1 / hpp3d_rot30_liver_1,
    bio_efw = 10^(1.5662 - (0.0108*(bio_headcircumf/10)) + (0.0468*(bio_abcircumf/10)) + 
                    (0.171*(bio_femurlength/10)) + (0.00034*((bio_headcircumf/10)**2)) - 
                    (0.003685*((bio_abcircumf/10)*(bio_femurlength/10)))),
    log_liver = log2(hpp3d_rot30_liver_1),
    log_brain = log2(hpp3d_rot30_brain_1),
    a_sample = as.integer(any(!is.na(hpp3d_rot30_brain_1) | !is.na(hpp3d_rot30_liver_1)))
  ) %>% 
  ungroup()

# ------------------------------------------------------------------------------
# Exposure transformations
# ------------------------------------------------------------------------------

data <- data %>% 
  mutate(across(all_of(all_exposures), 
                log2, 
                .names = "log_{.col}"))

data <- data %>% 
  mutate(across(all_of(all_exposures),
                ~ log2(.x) / IQR(log2(.x), na.rm = TRUE),
                .names = "iqr_{.col}"))

# ------------------------------------------------------------------------------
# Categorical recodes
# ------------------------------------------------------------------------------

data <- data %>% 
  mutate(bwga_zcat = case_when(SGA == 1 ~ "SGA",
                               LGA == 1 ~ "LGA", 
                               TRUE ~ "AGA"),
         race_eth = ifelse(race_eth == "Hispanic", "Other", race_eth))

# ------------------------------------------------------------------------------
# Factor conversions
# ------------------------------------------------------------------------------

data <- data %>% 
  mutate(Record = factor(Record),
         drugs_new = factor(drugs_new, levels = c("No drugs", "Drugs")),
         alcohol_new = factor(alcohol_new, levels = c("No alcohol", "Alcohol")),
         smoking = factor(smoking, levels = c("Never smoked", "Smoked during 3 months before pregnancy")),
         sex_nb = factor(sex_nb, levels = c("Female", "Male")),
         highest_edu_r = factor(highest_edu_r, levels = c("High school graduate or below", "Some college, technical school or associates degree", "4-year college degree")),
         race_eth = factor(race_eth, levels = c("Black Non-Hispanic", "White Non-Hispanic", "Other")),
         Any_prior_preg = factor(Any_prior_preg, levels = c("Yes", "No")),
         clinicsite = factor(clinicsite, levels = c("EVMS", "UTMB")),
         marital_status_r = factor(marital_status_r, levels = c("Married / Living with Partner", "Single/Divorced/Widowed/Separated")),
         insurance_r = factor(insurance_r, levels = c("Public/Medicaid", "Private Insurance/Self-pay/Uninsured")),
         employment = factor(employment, levels = c("None", "Full-Time", "Part-Time")),
         income = factor(income, levels = c("Less than $30,000", "$30,000-$39,999", "$40,000-$49,999", "$50,000-$74,999", "$75,000-$99,999", "More than $100,000")),
         SGA = factor(SGA, levels = c("0", "1")),
         LGA = factor(LGA, levels = c("0", "1")))


write_csv(data, "derived_data\\cleaned_dataset.csv", row.names = FALSE)