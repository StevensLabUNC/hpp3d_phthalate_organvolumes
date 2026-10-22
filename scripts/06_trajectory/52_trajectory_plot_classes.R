library(lcmm)
library(patchwork)
library(tidyverse)

brain3 <- readRDS("results\\models\\03_trajectory\\fits\\trajectory_3class_brain.rds")
liver3 <- readRDS("results\\models\\03_trajectory\\fits\\trajectory_3class_liver.rds")
efw3 <- readRDS("results\\models\\03_trajectory\\fits\\trajectory_3class_efw.rds")

pred <- data.frame(ga_us = seq(91, 259, by = 7))
pred$ga_sq <- pred$ga_us^2
pred$sex_nb <- 0

pred_brain3 <- predictY(brain3, newdata = pred)
pred_liver3 <- predictY(liver3, newdata = pred)
pred_efw3 <- predictY(efw3, newdata = pred)

pred_brain3$pred <- 2^(pred_brain3$pred)
pred_liver3$pred <- 2^(pred_liver3$pred)
pred_efw3$pred <- 2^(pred_efw3$pred)

brain3tab <- pred_brain3$pred %>% 
  as_tibble() %>% 
  rename("Class1" = Ypred_class1,
         "Class2" = Ypred_class2,
         "Class3" = Ypred_class3) %>% 
  mutate(out = "brain",
         ga_us = seq(91, 259, by = 7)) %>% 
  pivot_longer(cols = 1:3,
               names_to = "Class") %>% 
  mutate(Class = factor(Class, levels = c("Class3", "Class2", "Class1")))

liver3tab <- pred_liver3$pred %>% 
  as_tibble() %>% 
  rename("Class1" = Ypred_class1,
         "Class2" = Ypred_class2,
         "Class3" = Ypred_class3) %>% 
  mutate(out = "liver",
         ga_us = seq(91, 259, by = 7)) %>% 
  pivot_longer(cols = 1:3,
               names_to = "Class")  %>% 
  mutate(Class = factor(Class, levels = c("Class3", "Class2", "Class1")))

efw3tab <- pred_efw3$pred %>% 
  as_tibble() %>% 
  rename("Class1" = Ypred_class1,
         "Class2" = Ypred_class2,
         "Class3" = Ypred_class3) %>% 
  mutate(out = "efw",
         ga_us = seq(91, 259, by = 7)) %>% 
  pivot_longer(cols = 1:3,
               names_to = "Class")  %>% 
  mutate(Class = factor(Class, levels = c("Class3", "Class2", "Class1")))

brain3fig <- brain3tab %>% 
  ggplot(aes(x = ga_us, y = value, color = Class)) +
  geom_line(lwd = 1.5) + 
  ggtitle("Predicted trajectories for brain volume") +
  xlab("Gestational age (days)") +
  ylab("Brain volume (cm^3)")+
  scale_color_manual(values = c("#222222", 
                                "#B2182B",
                                "#1B7837")) +
  theme(legend.position = "none")

liver3fig <- liver3tab %>% 
  ggplot(aes(x = ga_us, y = value, color = Class)) +
  geom_line(lwd = 1.5) + 
  ggtitle("Predicted trajectories for liver volume") +
  xlab("Gestational age (days)") +
  ylab("Liver volume (cm^3)")+
  scale_color_manual(values = c("#222222", 
                                "#B2182B",
                                "#1B7837")) +
  theme(legend.position = "none")

efw3fig <- efw3tab %>% 
  ggplot(aes(x = ga_us, y = value, color = Class)) +
  geom_line(lwd = 1.5) + 
  ggtitle("Predicted trajectories for EFW") +
  xlab("Gestational age (days)") +
  ylab("Estimated fetal weight (g)")+
  scale_color_manual(values = c("#222222", 
                                "#B2182B",
                                "#1B7837"),
                     labels = c("Large, n = 56 (27%)",
                                "Medium, n = 101 (49%)",
                                "Small, n = 49, (24%)"))

fig3 <- (brain3fig | liver3fig | efw3fig)

saveRDS(fig3, "results\\figures\\06_trajectory\\trajectory_3class_curves.rds")
ggsave("results\\figures\\06_trajectory\\trajectory_3class_curves.png", fig3, width = 14, height = 6)


brain2 <- readRDS("results\\models\\03_trajectory\\fits\\trajectory_2class_brain.rds")
liver2 <- readRDS("results\\models\\03_trajectory\\fits\\trajectory_2class_liver.rds")
efw2 <- readRDS("results\\models\\03_trajectory\\fits\\trajectory_2class_efw.rds")

pred_brain2 <- predictY(brain2, newdata = pred)
pred_liver2 <- predictY(liver2, newdata = pred)
pred_efw2 <- predictY(efw2, newdata = pred)

pred_brain2$pred <- 2^(pred_brain2$pred)
pred_liver2$pred <- 2^(pred_liver2$pred)
pred_efw2$pred <- 2^(pred_efw2$pred)

brain2tab <- pred_brain2$pred %>% 
  as_tibble() %>% 
  rename("Class1" = Ypred_class1,
         "Class2" = Ypred_class2) %>% 
  mutate(out = "brain",
         ga_us = seq(91, 259, by = 7)) %>% 
  pivot_longer(cols = 1:2,
               names_to = "Class") %>% 
  mutate(Class = factor(Class, levels = c("Class2", "Class1")))

liver2tab <- pred_liver2$pred %>% 
  as_tibble() %>% 
  rename("Class1" = Ypred_class1,
         "Class2" = Ypred_class2) %>% 
  mutate(out = "liver",
         ga_us = seq(91, 259, by = 7)) %>% 
  pivot_longer(cols = 1:2,
               names_to = "Class")  %>% 
  mutate(Class = factor(Class, levels = c("Class2", "Class1")))

efw2tab <- pred_efw2$pred %>% 
  as_tibble() %>% 
  rename("Class1" = Ypred_class1,
         "Class2" = Ypred_class2) %>% 
  mutate(out = "efw",
         ga_us = seq(91, 259, by = 7)) %>% 
  pivot_longer(cols = 1:2,
               names_to = "Class")  %>% 
  mutate(Class = factor(Class, levels = c("Class2", "Class1")))

brain2fig <- brain2tab %>% 
  ggplot(aes(x = ga_us, y = value, color = Class)) +
  geom_line(lwd = 1.5) + 
  ggtitle("Predicted trajectories for brain volume") +
  xlab("Gestational age (days)") +
  ylab("Brain volume (cm^3)")+
  scale_color_manual(values = c("#222222", 
                                "darkgray")) +
  theme(legend.position = "none")

liver2fig <- liver2tab %>% 
  ggplot(aes(x = ga_us, y = value, color = Class)) +
  geom_line(lwd = 1.5) + 
  ggtitle("Predicted trajectories for liver volume") +
  xlab("Gestational age (days)") +
  ylab("Liver volume (cm^3)")+
  scale_color_manual(values = c("#222222", 
                                "darkgray")) +
  theme(legend.position = "none")

efw2fig <- efw2tab %>% 
  ggplot(aes(x = ga_us, y = value, color = Class)) +
  geom_line(lwd = 1.5) + 
  ggtitle("Predicted trajectories for EFW") +
  xlab("Gestational age (days)") +
  ylab("Estimated fetal weight (g)")+
  scale_color_manual(values = c("#222222", 
                                "darkgray"),
                     labels = c("Large, n = 135 (66%)",
                                "Small, n = 71, (34%)"))

fig2 <- (brain2fig | liver2fig | efw2fig)

saveRDS(fig2, "results\\figures\\06_trajectory\\trajectory_2class_curves.rds")
ggsave("results\\figures\\06_trajectory\\trajectory_2class_curves.png", fig2, width = 14, height = 6)
