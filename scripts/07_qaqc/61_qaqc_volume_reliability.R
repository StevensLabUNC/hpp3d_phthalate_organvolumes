library(tidyverse)
library(lme4)

raw_data_path <- Sys.getenv("RAW_DATA")

volumes <- read_csv(raw_data_path)

# Function for Calculating Intra/Inter-Rater Reliability
reliability <- function(data, period){
  
  df <- data %>% filter(preg_period == period)
  
  mod <- lmer(volume ~ sex_nb +
                (1 | Record) +
                (1 | sono_id) +
                (1 | Record:sono_id),
              data = df,
              REML = TRUE)
  
  var_record <- summary(mod)$varcor$Record[1,1]
  var_sono <- summary(mod)$varcor$sono_id[1,1]
  var_record_sono <- summary(mod)$varcor$`Record:sono_id`[1,1]
  var_resid <- (summary(mod)$sigma)^2
  
  var_total <- var_record + var_sono + var_record_sono + var_resid
  
  tibble(
    Pregnancy_Period = period,
    IntraRaterReliability = (var_record + var_sono + var_record_sono) / var_total,
    InterRaterReliability = var_record / var_total
  )
}

# 15 Degree Liver Volumes
liver15 <- volumes %>%
  select(Record, visit, sex_nb, ga_us, hpp3d_liver_image_qual, 
         hpp3d_sono_id, hpp3d_rot15_liver_1, hpp3d_rot15_liver_2,
         hpp3d_sono_id_QC2, hpp3d_rot15_liver_vol1_QC2, hpp3d_rot15_liver_vol2_QC2,
         hpp3d_sono_id_QC3, hpp3d_rot15_liver_vol1_QC3, hpp3d_rot15_liver_vol2_QC3) %>% 
  
  filter(!is.na(hpp3d_rot15_liver_1)) %>% 
  
  pivot_longer(cols = c(hpp3d_rot15_liver_1, hpp3d_rot15_liver_2,
                        hpp3d_rot15_liver_vol1_QC2, hpp3d_rot15_liver_vol2_QC2,
                        hpp3d_rot15_liver_vol1_QC3, hpp3d_rot15_liver_vol2_QC3),
               names_to = "measurement_number",
               values_to = "volume") %>% 
  
  mutate(sono_id = case_when(measurement_number %in% c("hpp3d_rot15_liver_1", "hpp3d_rot15_liver_2") ~ hpp3d_sono_id,
                             measurement_number %in% c("hpp3d_rot15_liver_vol1_QC2", "hpp3d_rot15_liver_vol2_QC2") ~ hpp3d_sono_id_QC2,
                             measurement_number %in% c("hpp3d_rot15_liver_vol1_QC3", "hpp3d_rot15_liver_vol2_QC3") ~ hpp3d_sono_id_QC3),
         
         preg_period = case_when(ga_us <= 140 ~ 1,
                                 ga_us > 140 & ga_us <= 210 ~ 2,
                                 ga_us > 210 ~ 3)) %>% 
  
  select(Record, visit, sex_nb, ga_us, preg_period, sono_id, volume, hpp3d_liver_image_qual) %>% 
  arrange(Record, visit)

liver15results <- map_dfr(1:3, ~ reliability(liver15, .x))

write.csv(liver15results, "results\\qaqc\\liver15reliability.csv", row.names = FALSE)

# 30 Degree Liver Volumes
liver30 <- volumes %>%
  select(Record, visit, sex_nb, ga_us, hpp3d_liver_image_qual, 
         hpp3d_sono_id, hpp3d_rot30_liver_1, hpp3d_rot30_liver_2,
         hpp3d_sono_id_QC2, hpp3d_rot30_liver_vol1_QC2, hpp3d_rot30_liver_vol2_QC2,
         hpp3d_sono_id_QC3, hpp3d_rot30_liver_vol1_QC3, hpp3d_rot30_liver_vol2_QC3) %>% 
  
  filter(!is.na(hpp3d_rot30_liver_1) & !is.na(hpp3d_rot30_liver_vol1_QC2)) %>% 
  
  pivot_longer(cols = c(hpp3d_rot30_liver_1, hpp3d_rot30_liver_2,
                        hpp3d_rot30_liver_vol1_QC2, hpp3d_rot30_liver_vol2_QC2,
                        hpp3d_rot30_liver_vol1_QC3, hpp3d_rot30_liver_vol2_QC3),
               names_to = "measurement_number",
               values_to = "volume") %>% 
  
  mutate(sono_id = case_when(measurement_number %in% c("hpp3d_rot30_liver_1", "hpp3d_rot30_liver_2") ~ hpp3d_sono_id,
                             measurement_number %in% c("hpp3d_rot30_liver_vol1_QC2", "hpp3d_ro30_liver_vol2_QC2") ~ hpp3d_sono_id_QC2,
                             measurement_number %in% c("hpp3d_rot30_liver_vol1_QC3", "hpp3d_rot30_liver_vol2_QC3") ~ hpp3d_sono_id_QC3),
         
         preg_period = case_when(ga_us <= 140 ~ 1,
                                 ga_us > 140 & ga_us <= 210 ~ 2,
                                 ga_us > 210 ~ 3)) %>% 
  
  select(Record, visit, sex_nb, ga_us, preg_period, sono_id, volume, hpp3d_liver_image_qual) %>% 
  arrange(Record, visit)

liver30results <- map_dfr(1:3, ~ reliability(liver30, .x))

write.csv(liver30results, "results\\qaqc\\liver30reliability.csv", row.names = FALSE)

# 15 Degree Brain Volumes
brain15 <- volumes %>%
  select(Record, visit, sex_nb, ga_us, hpp3d_brain_image_qual, 
         hpp3d_sono_id, hpp3d_rot15_brain_1, hpp3d_rot15_brain_2,
         hpp3d_sono_id_QC2, hpp3d_rot15_brain_1_QC2, hpp3d_rot15_brain_2_QC2,
         hpp3d_sono_id_QC3, hpp3d_rot15_brain_1_QC3, hpp3d_rot15_brain_2_QC3) %>% 
  
  filter(!is.na(hpp3d_rot15_brain_1)) %>% 
  
  pivot_longer(cols = c(hpp3d_rot15_brain_1, hpp3d_rot15_brain_2,
                        hpp3d_rot15_brain_1_QC2, hpp3d_rot15_brain_2_QC2,
                        hpp3d_rot15_brain_1_QC3, hpp3d_rot15_brain_2_QC3),
               names_to = "measurement_number",
               values_to = "volume") %>% 
  
  mutate(sono_id = case_when(measurement_number %in% c("hpp3d_rot15_brain_1", "hpp3d_rot15_brain_2") ~ hpp3d_sono_id,
                             measurement_number %in% c("hpp3d_rot15_brain_1_QC2", "hpp3d_rot15_brain_2_QC2") ~ hpp3d_sono_id_QC2,
                             measurement_number %in% c("hpp3d_rot15_brain_1_QC3", "hpp3d_rot15_brain_2_QC3") ~ hpp3d_sono_id_QC3),
         
         preg_period = case_when(ga_us <= 140 ~ 1,
                                 ga_us > 140 & ga_us <= 210 ~ 2,
                                 ga_us > 210 ~ 3)) %>% 
  
  select(Record, visit, sex_nb, ga_us, preg_period, sono_id, volume, hpp3d_brain_image_qual) %>% 
  arrange(Record, visit)

brain15results <- map_dfr(1:3, ~ reliability(brain15, .x))

write.csv(brain15results, "results\\qaqc\\brain15reliability.csv", row.names = FALSE)

# 30 Degree Brain Volumes
brain30 <- volumes %>%
  select(Record, visit, sex_nb, ga_us, hpp3d_brain_image_qual, 
         hpp3d_sono_id, hpp3d_rot30_brain_1, hpp3d_rot30_brain_2,
         hpp3d_sono_id_QC2, hpp3d_rot30_brain_1_QC2, hpp3d_rot30_brain_2_QC2,
         hpp3d_sono_id_QC3, hpp3d_rot30_brain_1_QC3, hpp3d_rot30_brain_2_QC3) %>% 
  
  filter(!is.na(hpp3d_rot30_brain_1) & !is.na(hpp3d_rot30_brain_2_QC2)) %>% 
  
  pivot_longer(cols = c(hpp3d_rot30_brain_1, hpp3d_rot30_brain_2,
                        hpp3d_rot30_brain_1_QC2, hpp3d_rot30_brain_2_QC2,
                        hpp3d_rot30_brain_1_QC3, hpp3d_rot30_brain_2_QC3),
               names_to = "measurement_number",
               values_to = "volume") %>% 
  
  mutate(sono_id = case_when(measurement_number %in% c("hpp3d_rot30_brain_1", "hpp3d_rot30_brain_2") ~ hpp3d_sono_id,
                             measurement_number %in% c("hpp3d_rot30_brain_1_QC2", "hpp3d_rot30_brain_2_QC2") ~ hpp3d_sono_id_QC2,
                             measurement_number %in% c("hpp3d_rot30_brain_1_QC3", "hpp3d_rot30_brain_2_QC3") ~ hpp3d_sono_id_QC3),
         
         preg_period = case_when(ga_us <= 140 ~ 1,
                                 ga_us > 140 & ga_us <= 210 ~ 2,
                                 ga_us > 210 ~ 3)) %>% 
  
  select(Record, visit, sex_nb, ga_us, preg_period, sono_id, volume, hpp3d_brain_image_qual) %>% 
  arrange(Record, visit)

brain30results <- map_dfr(1:3, ~ reliability(brain30, .x))

write.csv(brain30results, "results\\qaqc\\brain30reliability.csv", row.names = FALSE)
