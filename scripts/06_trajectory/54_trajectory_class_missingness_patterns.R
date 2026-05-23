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

mod4 <- readRDS("results\\models\\03_trajectory\\fits\\trajectory_4class_multivariate.rds")
mbrain4 <- readRDS("results\\models\\03_trajectory\\fits\\trajectory_4class_brain.rds")
mliver4 <- readRDS("results\\models\\03_trajectory\\fits\\trajectory_4class_liver.rds")
mefw4 <- readRDS("results\\models\\03_trajectory\\fits\\trajectory_4class_efw.rds")

post <- predictClass(mod4, imp_data, subject = "Record")

data <- merge(imp_data, post, by = "Record") %>% 
  select(Record, visit, brain, liver, efw, class, probYT1, probYT2, probYT3, probYT4)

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
