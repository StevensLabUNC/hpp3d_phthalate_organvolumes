library(tidyverse)
library(mice)

data <- read.csv("derived_data\\cleaned_dataset.csv") %>% 
  filter(!(is.na(ga_us))) %>% 
  mutate(log_efw = log2(bio_efw)) %>% 
  filter(clinicsite == "EVMS") %>% 
  mutate(drugs_new = factor(drugs_new, levels = c("No drugs", "Drugs")),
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

init <- mice(data, maxit=0)
meth <- init$method
predM <- init$predictorMatrix

meth[1:160] <- ""
meth[c("bio_femurlength", "bio_headcircumf", "bio_abcircumf", "log_efw", "log_brain", "log_liver")] <- "2l.lmer"
meth[c("age", "bmi")] <- "pmm"
meth[c("sex_nb", "marital_status_r", "insurance_r")] <- "logreg"
meth[c("highest_edu_r", "employment", "income")] <- "polyreg"

predM[,] <- 0
# cluster variable for multi-level models
predM[c("bio_femurlength", "bio_headcircumf", "bio_abcircumf", "log_efw", "log_brain", "log_liver"), "Record"] <- -2

# femur length
predM["bio_femurlength", c("ga_us", "ga_sq", "bio_headcircumf", "bio_abcircumf", "log_efw", "log_brain", "log_liver", "sex_nb")] <- 1

# head circumference
predM["bio_headcircumf", c("ga_us", "ga_sq", "bio_femurlength", "bio_abcircumf", "log_efw", "log_brain", "log_liver", "sex_nb")] <- 1

# abdominal circumference
predM["bio_abcircumf", c("ga_us", "ga_sq", "bio_femurlength", "bio_headcircumf", "log_efw", "log_brain", "log_liver", "sex_nb")] <- 1

# estimated fetal weight
predM["log_efw", c("ga_us", "ga_sq", "bio_femurlength", "bio_headcircumf", "bio_abcircumf", "log_brain", "log_liver", "sex_nb")] <- 1

# brain volume
predM["log_brain", c("ga_us", "ga_sq", "bio_femurlength", "bio_headcircumf", "bio_abcircumf", "log_efw", "log_liver", "sex_nb")] <- 1

# liver volume
predM["log_liver", c("ga_us", "ga_sq", "bio_femurlength", "bio_headcircumf", "bio_abcircumf", "log_efw", "log_brain", "sex_nb")] <- 1

# fetal sex
predM["sex_nb", c("bio_femurlength", "bio_headcircumf", "bio_abcircumf", "log_efw", "log_brain", "log_liver")] <- 1

# maternal age
predM["age", c("bmi", "drugs_new", "alcohol_new", "smoking", "highest_edu_r", "race_eth", 
               "Any_prior_preg", "marital_status_r", "insurance_r", "employment", "income")] <- 1

# education
predM["highest_edu_r", c("age", "bmi", "drugs_new", "alcohol_new", "smoking", "race_eth", 
               "Any_prior_preg", "marital_status_r", "insurance_r", "employment", "income")] <- 1

# maternal bmi
predM["bmi", c("age", "drugs_new", "alcohol_new", "smoking", "highest_edu_r", "race_eth", 
                         "Any_prior_preg", "marital_status_r", "insurance_r", "employment", "income")] <- 1

# marital status
predM["marital_status_r", c("age", "bmi", "drugs_new", "alcohol_new", "smoking", "highest_edu_r", "race_eth", 
                         "Any_prior_preg", "insurance_r", "employment", "income")] <- 1

# insurance
predM["insurance_r", c("age", "bmi", "drugs_new", "alcohol_new", "smoking", "highest_edu_r", "race_eth", 
                            "Any_prior_preg", "marital_status_r", "employment", "income")] <- 1

# employment
predM["employment", c("age", "bmi", "drugs_new", "alcohol_new", "smoking", "highest_edu_r", "race_eth", 
                       "Any_prior_preg", "insurance_r", "marital_status_r", "income")] <- 1

# income
predM["income", c("age", "bmi", "drugs_new", "alcohol_new", "smoking", "highest_edu_r", "race_eth", 
                      "Any_prior_preg", "insurance_r", "marital_status_r", "employment")] <- 1

imp_data <- mice(data,
                 method = meth,
                 predictorMatrix = predM,
                 m = 10,
                 maxit = 20,
                 seed = 33)

long_data <- complete(imp_data, action = "long", include = TRUE)

write.csv(long_data, "derived_data\\imputed_dataset.csv", row.names = FALSE)
