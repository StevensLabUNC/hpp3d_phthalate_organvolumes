library(tidyverse)
library(lcmm)

raw_data_path <- Sys.getenv("RAW_DATA")

imp_data <- read.csv("derived_data\\imputed_dataset.csv") %>%
  filter(.imp == 0) %>% 
  filter(visit %in% c(1, 4, 5, 7)) %>% 
  mutate(brain = 2^(log_brain),
         liver = 2^(log_liver),
         efw = 2^(log_efw))

mod4 <- readRDS("results\\models\\03_trajectory\\fits\\trajectory_4class_multivariate.rds")

post <- predictClass(mod4, imp_data, subject = "Record")

outs <- read_csv(raw_data_path) %>% 
  select(Record, gdm_mom, preeclampsia_mom, sup_preeclampsia_mom, ghypertension_mom,
         ga_weeks_delivery, wgtg_nb, apgar_5min_nb, nicu) %>% 
  group_by(Record) %>% 
  slice(1) %>% 
  ungroup()

outs <- outs %>% 
  mutate(hpd_mom = ifelse((preeclampsia_mom == "Yes" | 
                             sup_preeclampsia_mom == "Yes" |
                             ghypertension_mom == "Yes"), "Yes", "No"),
         apgar_bin = ifelse(as.numeric(apgar_5min_nb) < 7, "Bad", "Good")) %>% 
  select(Record, gdm_mom, hpd_mom, ga_weeks_delivery, wgtg_nb, apgar_bin, nicu)

postout <- merge(post, outs, all.x = TRUE, by = "Record") %>% 
  filter(!is.na(wgtg_nb))

table(postout$class, postout$gdm_mom)
table(postout$class, postout$hpd_mom)
table(postout$class, postout$apgar_bin)
table(postout$class, postout$nicu)

fisher.test(table(postout$class, postout$gdm_mom))
fisher.test(table(postout$class, postout$hpd_mom))
fisher.test(table(postout$class, postout$apgar_bin))
fisher.test(table(postout$class, postout$nicu))

fisher.test(matrix(c(32, 5, 34, 9, 89, 6, 23, 7), nrow = 4, byrow = T))

summary(aov(wgtg_nb ~ factor(class), data = postout))

postout %>% 
  ggplot(aes(x = factor(class), y = wgtg_nb, fill = factor(class))) +
  geom_boxplot() +
  labs(x = "Class",
       y = "Birthweight (g)",
       fill = "Class",
       title = "Birthweight")

summary(aov(ga_weeks_delivery ~ factor(class), data = postout))

postout %>% 
  ggplot(aes(x = factor(class), y = ga_weeks_delivery, fill = factor(class))) +
  geom_boxplot() +
  labs(x = "Class",
       y = "GA at Delivery (Weeks)",
       fill = "Class",
       title = "Gestational Age at Delivery")

postout_long <- postout %>% 
  select(-class) %>% 
  pivot_longer(cols = starts_with("prob"),
               names_to = "class",
               values_to = "weight") %>% 
  mutate(gdm_mom = ifelse(gdm_mom == "Yes", 1, 0),
         hpd_mom = ifelse(hpd_mom == "Yes", 1, 0),
         apgar_bin = ifelse(apgar_bin == "Bad", 1, 0),
         nicu = case_when(nicu == "Yes" ~ 1,
                          nicu == "No" ~ 0,
                          nicu == "Missing" ~ NA))

fit_null <- glm(nicu ~ 1, data = postout_long,
                family = "binomial",
                weights = weight)
fit_full <- glm(nicu ~ factor(class), data = postout_long,
                family = "binomial",
                weights = weight)
anova(fit_null, fit_full, test = "LRT")

fit_null <- lm(ga_weeks_delivery ~ 1, data = postout_long,
               weights = weight)
fit_full <- lm(ga_weeks_delivery ~ factor(class), data = postout_long,
               weights = weight)
anova(fit_null, fit_full)
