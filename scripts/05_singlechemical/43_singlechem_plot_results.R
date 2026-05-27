library(tidyverse)

exps <- c("MEP", "ΣDnBP", "ΣDiBP", "MBzP", "MCPP", "ΣDEHP", "ΣDiNP", "MCNP", "ΣDEHTP", "ΣDINCH")

liver <- read.csv("results\\models\\02_singlechemical\\single_chemical_liver.csv") %>% 
  mutate(adjustment = rep(c("unadj", "adj"), 10),
         exp = rep(exps, each = 2)) %>% 
  mutate(exp = factor(exp, levels = exps))

liver_p <- ggplot(liver, aes(x = est, y = exp, shape = adjustment)) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "gray50") +
  geom_errorbar(aes(xmin = lcl, xmax = ucl),
                position = position_dodge(width = 0.6),
                width = 0.2,
                linewidth = 0.6) +
  geom_point(position = position_dodge(width = 0.6),
             size = 2) +
  labs(title = "Pregnancy-Average Exposure\nSingle Chemical Models",
       subtitle = "Liver Volume",
       x = "Percent change associated with one IQR increase in exposure biomarker",
       shape = "Model") +
  theme(axis.title.y = element_blank()) + 
  scale_y_discrete(limits = rev) +
  scale_shape_discrete(labels = c(
    adj = "Adjusted",
    unadj = "Unadjusted"),
    guide = guide_legend(reverse = TRUE)) 

ggsave("results\\figures\\05_singlechemical\\forest_singlechem_liver.png", liver_p, width = 5, height = 8, dpi = 300)


brain <- read.csv("results\\models\\02_singlechemical\\single_chemical_brain.csv") %>% 
  mutate(adjustment = rep(c("unadj", "adj"), 10),
         exp = rep(exps, each = 2)) %>% 
  mutate(exp = factor(exp, levels = exps))

brain_p <- ggplot(brain, aes(x = est, y = exp, shape = adjustment)) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "gray50") +
  geom_errorbar(aes(xmin = lcl, xmax = ucl),
                position = position_dodge(width = 0.6),
                width = 0.2,
                linewidth = 0.6) +
  geom_point(position = position_dodge(width = 0.6),
             size = 2) +
  labs(title = "Pregnancy-Average Exposure\nSingle Chemical Models",
       subtitle = "Brain Volume",
       x = "Percent change associated with one IQR increase in exposure biomarker",
       shape = "Model") +
  theme(axis.title.y = element_blank()) + 
  scale_y_discrete(limits = rev) +
  scale_shape_discrete(labels = c(
    adj = "Adjusted",
    unadj = "Unadjusted"),
    guide = guide_legend(reverse = TRUE)) 

ggsave("results\\figures\\05_singlechemical\\forest_singlechem_brain.png", brain_p, width = 5, height = 8, dpi = 300)


brain_liver <- read.csv("results\\models\\02_singlechemical\\single_chemical_brain_liver.csv") %>% 
  mutate(adjustment = rep(c("unadj", "adj"), 10),
         exp = rep(exps, each = 2)) %>% 
  mutate(exp = factor(exp, levels = exps))

brain_liver_p <- ggplot(brain_liver, aes(x = est, y = exp, shape = adjustment)) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "gray50") +
  geom_errorbar(aes(xmin = lcl, xmax = ucl),
                position = position_dodge(width = 0.6),
                width = 0.2,
                linewidth = 0.6) +
  geom_point(position = position_dodge(width = 0.6),
             size = 2) +
  labs(title = "Pregnancy-Average Exposure\nSingle Chemical Models",
       subtitle = "Brain:Liver Volume Ratio",
       x = "Percent change associated with one IQR increase in exposure biomarker",
       shape = "Model") +
  theme(axis.title.y = element_blank()) + 
  scale_y_discrete(limits = rev) +
  scale_shape_discrete(labels = c(
    adj = "Adjusted",
    unadj = "Unadjusted"),
    guide = guide_legend(reverse = TRUE)) 

ggsave("results\\figures\\05_singlechemical\\forest_singlechem_brain_liver.png", brain_liver_p, width = 5, height = 8, dpi = 300)


brain_efw <- read.csv("results\\models\\02_singlechemical\\single_chemical_brain_efw.csv") %>% 
  mutate(adjustment = rep(c("unadj", "adj"), 10),
         exp = rep(exps, each = 2)) %>% 
  mutate(exp = factor(exp, levels = exps))

brain_efw_p <- ggplot(brain_efw, aes(x = est, y = exp, shape = adjustment)) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "gray50") +
  geom_errorbar(aes(xmin = lcl, xmax = ucl),
                position = position_dodge(width = 0.6),
                width = 0.2,
                linewidth = 0.6) +
  geom_point(position = position_dodge(width = 0.6),
             size = 2) +
  labs(title = "Pregnancy-Average Exposure\nSingle Chemical Models",
       subtitle = "Brain:EFW Ratio",
       x = "Percent change associated with one IQR increase in exposure biomarker",
       shape = "Model") +
  theme(axis.title.y = element_blank()) + 
  scale_y_discrete(limits = rev) +
  scale_shape_discrete(labels = c(
    adj = "Adjusted",
    unadj = "Unadjusted"),
    guide = guide_legend(reverse = TRUE)) 

ggsave("results\\figures\\05_singlechemical\\forest_singlechem_brain_efw.png", brain_efw_p, width = 5, height = 8, dpi = 300)


brain_femur <- read.csv("results\\models\\02_singlechemical\\single_chemical_brain_femur.csv") %>% 
  mutate(adjustment = rep(c("unadj", "adj"), 10),
         exp = rep(exps, each = 2)) %>% 
  mutate(exp = factor(exp, levels = exps))

brain_femur_p <- ggplot(brain_femur, aes(x = est, y = exp, shape = adjustment)) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "gray50") +
  geom_errorbar(aes(xmin = lcl, xmax = ucl),
                position = position_dodge(width = 0.6),
                width = 0.2,
                linewidth = 0.6) +
  geom_point(position = position_dodge(width = 0.6),
             size = 2) +
  labs(title = "Pregnancy-Average Exposure\nSingle Chemical Models",
       subtitle = "Brain:Femur Ratio",
       x = "Percent change associated with one IQR increase in exposure biomarker",
       shape = "Model") +
  theme(axis.title.y = element_blank()) + 
  scale_y_discrete(limits = rev) +
  scale_shape_discrete(labels = c(
    adj = "Adjusted",
    unadj = "Unadjusted"),
    guide = guide_legend(reverse = TRUE)) 

ggsave("results\\figures\\05_singlechemical\\forest_singlechem_brain_femur.png", brain_femur_p, width = 5, height = 8, dpi = 300)


liver_efw <- read.csv("results\\models\\02_singlechemical\\single_chemical_liver_efw.csv") %>% 
  mutate(adjustment = rep(c("unadj", "adj"), 10),
         exp = rep(exps, each = 2)) %>% 
  mutate(exp = factor(exp, levels = exps))

liver_efw_p <- ggplot(liver_efw, aes(x = est, y = exp, shape = adjustment)) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "gray50") +
  geom_errorbar(aes(xmin = lcl, xmax = ucl),
                position = position_dodge(width = 0.6),
                width = 0.2,
                linewidth = 0.6) +
  geom_point(position = position_dodge(width = 0.6),
             size = 2) +
  labs(title = "Pregnancy-Average Exposure\nSingle Chemical Models",
       subtitle = "Liver:EFW Ratio",
       x = "Percent change associated with one IQR increase in exposure biomarker",
       shape = "Model") +
  theme(axis.title.y = element_blank()) + 
  scale_y_discrete(limits = rev) +
  scale_shape_discrete(labels = c(
    adj = "Adjusted",
    unadj = "Unadjusted"),
    guide = guide_legend(reverse = TRUE)) 

ggsave("results\\figures\\05_singlechemical\\forest_singlechem_liver_efw.png", liver_efw_p, width = 5, height = 8, dpi = 300)


liver_femur <- read.csv("results\\models\\02_singlechemical\\single_chemical_liver_femur.csv") %>% 
  mutate(adjustment = rep(c("unadj", "adj"), 10),
         exp = rep(exps, each = 2)) %>% 
  mutate(exp = factor(exp, levels = exps))

liver_femur_p <- ggplot(liver_femur, aes(x = est, y = exp, shape = adjustment)) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "gray50") +
  geom_errorbar(aes(xmin = lcl, xmax = ucl),
                position = position_dodge(width = 0.6),
                width = 0.2,
                linewidth = 0.6) +
  geom_point(position = position_dodge(width = 0.6),
             size = 2) +
  labs(title = "Pregnancy-Average Exposure\nSingle Chemical Models",
       subtitle = "Liver:Femur Ratio",
       x = "Percent change associated with one IQR increase in exposure biomarker",
       shape = "Model") +
  theme(axis.title.y = element_blank()) + 
  scale_y_discrete(limits = rev) +
  scale_shape_discrete(labels = c(
    adj = "Adjusted",
    unadj = "Unadjusted"),
    guide = guide_legend(reverse = TRUE)) 

ggsave("results\\figures\\05_singlechemical\\forest_singlechem_liver_femur.png", liver_femur_p, width = 5, height = 8, dpi = 300)
