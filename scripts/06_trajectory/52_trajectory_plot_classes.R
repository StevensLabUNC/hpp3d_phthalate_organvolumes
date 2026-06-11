library(lcmm)
library(patchwork)
library(tidyverse)

brain3 <- readRDS("results\\models\\03_trajectory\\fits\\trajectory_3class_brain.rds")
liver3 <- readRDS("results\\models\\03_trajectory\\fits\\trajectory_3class_liver.rds")
efw3 <- readRDS("results\\models\\03_trajectory\\fits\\trajectory_3class_efw.rds")

pred <- data.frame(ga_us = seq(91, 259, by = 7))
pred$ga_sq <- pred$ga_us^2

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
  mutate(Class = factor(Class, levels = c("Class3", "Class1", "Class2")))

liver3tab <- pred_liver3$pred %>% 
  as_tibble() %>% 
  rename("Class1" = Ypred_class1,
         "Class2" = Ypred_class2,
         "Class3" = Ypred_class3) %>% 
  mutate(out = "liver",
         ga_us = seq(91, 259, by = 7)) %>% 
  pivot_longer(cols = 1:3,
               names_to = "Class")  %>% 
  mutate(Class = factor(Class, levels = c("Class3", "Class1", "Class2")))

efw3tab <- pred_efw3$pred %>% 
  as_tibble() %>% 
  rename("Class1" = Ypred_class1,
         "Class2" = Ypred_class2,
         "Class3" = Ypred_class3) %>% 
  mutate(out = "efw",
         ga_us = seq(91, 259, by = 7)) %>% 
  pivot_longer(cols = 1:3,
               names_to = "Class")  %>% 
  mutate(Class = factor(Class, levels = c("Class3", "Class1", "Class2")))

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
                     labels = c("Large, n = 50 (24%)",
                                "Medium, n = 120 (56%)",
                                "Small, n = 43, (20%)"))

fig3 <- (brain3fig | liver3fig | efw3fig)

saveRDS(fig3, "results\\figures\\06_trajectory\\trajectory_3class_curves.rds")
ggsave("results\\figures\\06_trajectory\\trajectory_3class_curves.png", fig3, width = 14, height = 6)


brain4 <- readRDS("results\\models\\03_trajectory\\fits\\trajectory_4class_brain.rds")
liver4 <- readRDS("results\\models\\03_trajectory\\fits\\trajectory_4class_liver.rds")
efw4 <- readRDS("results\\models\\03_trajectory\\fits\\trajectory_4class_efw.rds")

pred_brain4 <- predictY(brain4, newdata = pred)
pred_liver4 <- predictY(liver4, newdata = pred)
pred_efw4 <- predictY(efw4, newdata = pred)

pred_brain4$pred <- 2^(pred_brain4$pred)
pred_liver4$pred <- 2^(pred_liver4$pred)
pred_efw4$pred <- 2^(pred_efw4$pred)

brain4tab <- pred_brain4$pred %>% 
  as_tibble() %>% 
  rename("Class1" = Ypred_class1,
         "Class2" = Ypred_class2,
         "Class3" = Ypred_class3,
         "Class4" = Ypred_class4) %>% 
  mutate(out = "brain",
         ga_us = seq(91, 259, by = 7)) %>% 
  pivot_longer(cols = 1:4,
               names_to = "Class") %>% 
  mutate(Class = factor(Class, levels = c("Class3", "Class2", "Class4", "Class1")))

liver4tab <- pred_liver4$pred %>% 
  as_tibble() %>% 
  rename("Class1" = Ypred_class1,
         "Class2" = Ypred_class2,
         "Class3" = Ypred_class3,
         "Class4" = Ypred_class4) %>% 
  mutate(out = "liver",
         ga_us = seq(91, 259, by = 7)) %>% 
  pivot_longer(cols = 1:4,
               names_to = "Class")  %>% 
  mutate(Class = factor(Class, levels = c("Class3", "Class2", "Class4", "Class1")))

efw4tab <- pred_efw4$pred %>% 
  as_tibble() %>% 
  rename("Class1" = Ypred_class1,
         "Class2" = Ypred_class2,
         "Class3" = Ypred_class3,
         "Class4" = Ypred_class4) %>% 
  mutate(out = "efw",
         ga_us = seq(91, 259, by = 7)) %>% 
  pivot_longer(cols = 1:4,
               names_to = "Class")  %>% 
  mutate(Class = factor(Class, levels = c("Class3", "Class2", "Class4", "Class1")))

brain4fig <- brain4tab %>% 
  ggplot(aes(x = ga_us, y = value, color = Class)) +
  geom_line(lwd = 1.5) + 
  ggtitle("Predicted trajectories for brain volume") +
  xlab("Gestational age (days)") +
  ylab("Brain volume (cm^3)")+
  scale_color_manual(values = c("#222222", 
                                "#B2182B",
                                "#2166AC",
                                "#1B7837")) +
  theme(legend.position = "none")

liver4fig <- liver4tab %>% 
  ggplot(aes(x = ga_us, y = value, color = Class)) +
  geom_line(lwd = 1.5) + 
  ggtitle("Predicted trajectories for liver volume") +
  xlab("Gestational age (days)") +
  ylab("Liver volume (cm^3)")+
  scale_color_manual(values = c("#222222", 
                                "#B2182B",
                                "#2166AC",
                                "#1B7837")) +
  theme(legend.position = "none")

efw4fig <- efw4tab %>% 
  ggplot(aes(x = ga_us, y = value, color = Class)) +
  geom_line(lwd = 1.5) + 
  ggtitle("Predicted trajectories for EFW") +
  xlab("Gestational age (days)") +
  ylab("Estimated fetal weight (g)")+
  scale_color_manual(values = c("#222222", 
                                "#B2182B",
                                "#2166AC",
                                "#1B7837"),
                     labels = c("Large, n = 52 (24%)",
                                "Medium with accelerated \nbrain growth, n = 60 (28%)",
                                "Medium with decelerated \nbrain growth, n = 63 (30%)",
                                "Small, n = 38, (18%)"))

fig4 <- (brain4fig | liver4fig | efw4fig)

saveRDS(fig4, "results\\figures\\06_trajectory\\trajectory_4class_curves.rds")
ggsave("results\\figures\\06_trajectory\\trajectory_4class_curves.png", fig4, width = 14, height = 6)
