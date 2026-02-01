library(tidyverse)

setwd("C:\\Users\\mowrerc\\phthalate_organvolumes")

covariates <- c("drugs_new", "alcohol_new", "age", "bmi", "smoking", "sex_nb", "highest_edu_r", "race_eth", "Any_prior_preg", "clinicsite", "marital_status_r", "insurance_r", "employment", "income")

preg_exposures <- c("preg_mep", "preg_dnbp", "preg_dibp", "preg_mbzp", "preg_mcpp", "preg_dehp", "preg_dinp", "preg_mcnp", "preg_dehtp", "preg_dinch")
t1_exposures <- c("tri1_mep", "tri1_dnbp", "tri1_dibp", "tri1_mbzp", "tri1_mcpp", "tri1_dehp", "tri1_dinp", "tri1_mcnp", "tri1_dehtp", "tri1_dinch")
t2_exposures <- c("tri2_mep", "tri2_dnbp", "tri2_dibp", "tri2_mbzp", "tri2_mcpp", "tri2_dehp", "tri2_dinp", "tri2_mcnp", "tri2_dehtp", "tri2_dinch")
t3_exposures <- c("tri3_mep", "tri3_dnbp", "tri3_dibp", "tri3_mbzp", "tri3_mcpp", "tri3_dehp", "tri3_dinp", "tri3_mcnp", "tri3_dehtp", "tri3_dinch")

biometrics <- c("bio_headcircumf", "bio_abcircumf", "bio_femurlength", "placental_volume_v1")

outcomes <- c("hpp3d_rot30_liver_1", "hpp3d_liver_image_qual", "hpp3d_rot30_brain_1", "hpp3d_brain_image_qual")

misc <- c("Record", "ga_us", "visit", "BWGA_zscore", "SGA", "LGA", "fgr_nb")

data <- read_csv("J:\\StevensLab\\The HPP3D Study\\Original Data\\hpp_hpp3d_deid_20250813.csv") %>% 
  select(any_of(c(misc, covariates, preg_exposures, t1_exposures, t2_exposures, t3_exposures, biometrics, outcomes)))


# Forms of gestational age
data <- data %>% 
  mutate(ga_sq = ga_us^2,
         ga_cub = ga_us^3)


# Remove poor quality brain and liver images (these are actually already NA)
# data <- data %>% 
#  mutate(hpp3d_rot30_liver_1 = ifelse(hpp3d_liver_image_qual == "Poor", NA, hpp3d_rot30_liver_1),
#         hpp3d_rot30_brain_1 = ifelse(hpp3d_brain_image_qual == "Poor", NA, hpp3d_rot30_brain_1))

# Create outcome ratios
data <- data %>% 
  mutate(hpp3d_brain_liver = hpp3d_rot30_brain_1 / hpp3d_rot30_liver_1,
         hpp3d_placenta_brain = placental_volume_v1 / hpp3d_rot30_brain_1,
         hpp3d_placenta_liver = placental_volume_v1 / hpp3d_rot30_liver_1)


# Estimated fetal weight using Hadlock's formula
data <- data %>% 
  mutate(bio_efw = 10^(1.5662 - (0.0108*(bio_headcircumf/10)) + (0.0468*(bio_abcircumf/10)) + 
                         (0.171*(bio_femurlength/10)) + (0.00034*((bio_headcircumf/10)**2)) - 
                         (0.003685*((bio_abcircumf/10)*(bio_femurlength/10)))))


# Log transformed outcomes
data <- data %>% 
  mutate(log_liver = log(hpp3d_rot30_liver_1),
         log_brain = log(hpp3d_rot30_brain_1))


# Create manual spline terms for gestational age
data <- data %>% 
  group_by(Record) %>% 
  mutate(visit4ga = ga_us[visit == 4][1],
         visit4ga = ifelse(is.na(visit4ga), 147, visit4ga),
         spl1 = ga_us,
         spl2 = pmax(0, ga_us - visit4ga)) %>% 
  ungroup()


# Birthweight category
data <- data %>% 
  mutate(bwga_zcat = case_when(SGA == 1 ~ "SGA",
                               LGA == 1 ~ "LGA", 
                               .default = "AGA"))


# Combine "Hispanic" and "Other" categories
data <- data %>% 
  mutate(race_eth = ifelse(race_eth == "Hispanic", "Other", race_eth))


# Indicator for if placental volume was measured
data <- data %>% 
  mutate(hpp3d_placental_sono_performed = ifelse(is.na(placental_volume_v1), 0, 1))


# Log transform exposures
data <- data %>% 
  mutate(across(all_of(c(preg_exposures, t1_exposures, t2_exposures, t3_exposures)),
                log,
                .names = "log_{.col}"))

# IQR standardize the log transformed exposures
data <- data %>% 
  mutate(across(all_of(c(preg_exposures, t1_exposures, t2_exposures, t3_exposures)),
                ~ log(.x) / IQR(log(.x), na.rm = TRUE),
                .names = "iqr_{.col}"))


# Write out cleaned dataset
write.csv(data, "derived_data//cleaned_dataset.csv", row.names = FALSE)
