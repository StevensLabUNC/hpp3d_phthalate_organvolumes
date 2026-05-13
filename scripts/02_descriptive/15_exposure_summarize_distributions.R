library(tidyverse)
library(reshape2)
library(gtsummary)
library(gt)

source("scripts\\99_utils\\config.R")

data <- read.csv("derived_data\\cleaned_dataset.csv") %>% 
  group_by(Record) %>% 
  slice(1) %>% 
  filter(a_sample == 1)

all_exps <- data[, c("Record", preg_exposures, t1_exposures)]

n_preg <- 213
n_t1 <- 180

lmw <- c("mep", "dnbp", "dibp")
hmw <- c("mbzp", "mcpp", "dehp", "dinp", "mcnp")
rep <- c("dehtp", "dinch")

all_long <- all_exps %>%
  pivot_longer(cols = 2:21,
               names_to = c("window", "exposure"),
               names_sep = "_",
               values_to = "value") %>% 
  pivot_wider(id_cols = c(Record, window),
              names_from = exposure,
              values_from = value)

exposure_table <- all_long %>% 
  tbl_summary(by = window,
              include = -c(Record),
              statistic = all_continuous() ~ "{median} ({p25}, {p75})",
              digits = all_continuous() ~ 2,
              missing = "no",
              label = list(
                mep = "MEP",
                dnbp = "ΣDnBP",
                dibp = "ΣDiBP",
                mbzp = "MBzP",
                mcpp = "MCPP",
                dehp = "ΣDEHP",
                dinp = "ΣDiNP",
                mcnp = "MCNP",
                dehtp = "ΣDEHTP",
                dinch = "ΣDINCH")) %>% 
  modify_header(label ~ "**Exposure Biomarker**",
                stat_1 ~ paste0("**Pregnancy-Average**<br>N = ", n_preg),
                stat_2 ~ paste0("**Early Pregnancy**<br>N = ", n_t1)) %>% 
  add_variable_group_header(header = "Low Molecular Weight Phthalates",
                            variables = lmw) %>% 
  add_variable_group_header(header = "High Molecular Weight Phthalates",
                            variables = hmw) %>% 
  add_variable_group_header(header = "Replacement Chemicals",
                            variables = rep)

gtsave(as_gt(exposure_table), "results\\tables\\02_exposure\\table_exposure_distribution.html")
