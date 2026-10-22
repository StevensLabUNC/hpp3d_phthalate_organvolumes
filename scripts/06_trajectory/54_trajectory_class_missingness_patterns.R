library(tidyverse)
library(lcmm)

source("scripts\\99_utils\\config.R")

raw_data_path <- Sys.getenv("RAW_DATA")

imp_data <- read.csv("derived_data\\imputed_dataset.csv") %>%
  filter(.imp == 0) %>% 
  filter(visit %in% c(1, 4, 5, 7)) %>% 
  mutate(brain = 2^(log_brain),
         liver = 2^(log_liver),
         efw = 2^(log_efw))

mod3 <- readRDS("results\\models\\03_trajectory\\fits\\trajectory_3class_multivariate.rds")
mbrain3 <- readRDS("results\\models\\03_trajectory\\fits\\trajectory_3class_brain.rds")
mliver3 <- readRDS("results\\models\\03_trajectory\\fits\\trajectory_3class_liver.rds")
mefw3 <- readRDS("results\\models\\03_trajectory\\fits\\trajectory_3class_efw.rds")

post <- predictClass(mod3, imp_data, subject = "Record")

data <- merge(imp_data, post, by = "Record") %>% 
  select(Record, visit, brain, liver, efw, class, probYT1, probYT2, probYT3)

table1 <- data %>% 
  group_by(Record, class) %>% 
  summarize(across(all_of(c("brain", "liver", "efw")),
                   ~ sum(!is.na(.x)),
                   .names = "{.col}"),
            n_records = n_distinct(Record),
            .groups = "drop") %>% 
  group_by(class) %>% 
  summarize(across(all_of(c("brain", "liver", "efw")),
                   list(mean = mean,
                        sd = sd),
                   .names = "{.col}_{.fn}"),
            n_records = n(),
            .groups = "drop")

write.csv(table1, "results\\tables\\05_trajectory\\avg_measurments_by_class.csv",
          row.names = FALSE)

table2 <- data %>% 
  group_by(class, visit) %>% 
  summarize(across(all_of(c("brain", "liver", "efw")),
                    ~ mean(!is.na(.x)),
                    .names = "{.col}"),
             n_records = n_distinct(Record),
             .groups = "drop")

write.csv(table2, "results\\tables\\05_trajectory\\missingness_by_class_visit.csv",
          row.names = FALSE)
