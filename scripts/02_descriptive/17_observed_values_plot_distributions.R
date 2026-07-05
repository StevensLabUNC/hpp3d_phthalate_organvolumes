library(tidyverse)
library(patchwork)

data <- read.csv("derived_data\\cleaned_dataset.csv") %>% 
  filter(visit %in% c(1, 4, 5, 7)) %>% 
  filter(a_sample == 1)

brain <- data %>% 
  ggplot(aes(x = ga_us/7, y = hpp3d_rot30_brain_1, shape = factor(visit), color = factor(visit))) +
  geom_point() +
  labs(x = "Gestational Age (weeks)",
       y = "Brain volume (cm^3)",
       shape = "Visit",
       color = "Visit",
       title = "Brain volume",
       subtitle = "Visit 1, n = 143; Visit 5, n = 154; Visit 7, n = 125")

liver <- data %>% 
  ggplot(aes(x = ga_us/7, y = hpp3d_rot30_liver_1, shape = factor(visit), color = factor(visit))) +
  geom_point() +
  labs(x = "Gestational Age (weeks)",
       y = "Liver volume (cm^3)",
       shape = "Visit",
       color = "Visit",
       title = "Liver volume",
       subtitle = "Visit 1, n = 138; Visit 5, n = 157; Visit 7, n = 155")


fl <- data %>% 
  ggplot(aes(x = ga_us/7, y = bio_femurlength, shape = factor(visit), color = factor(visit))) +
  geom_point() +
  labs(x = "Gestational Age (weeks)",
       y = "Femur length (mm)",
       shape = "Visit",
       color = "Visit",
       title = "Femur length",
       subtitle = "Visit 1, n = 212; Visit 4, n = 187; Visit 7, n = 183")

efw <- data %>% 
  ggplot(aes(x = ga_us/7, y = bio_efw, shape = factor(visit), color = factor(visit))) +
  geom_point() +
  labs(x = "Gestational Age (weeks)",
       y = "Estimated fetal weight (g)",
       shape = "Visit",
       color = "Visit",
       title = "Estimated fetal weight",
       subtitle = "Visit 1, n = 211; Visit 4, n = 187; Visit 7, n = 183")

comb <- (brain | liver) /
        (fl | efw)

ggsave("results\\figures\\01_descriptive\\observed_multipanel.png", comb, width = 15, height = 8)

view(data %>% filter(visit == 7 & !is.na(bio_efw)))
