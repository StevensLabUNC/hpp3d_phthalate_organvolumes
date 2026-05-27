library(tidyverse)

liver <- read.csv("results\\models\\01_multichemical\\preg_average\\preg_average_liver.csv") %>% 
  mutate(out = "liver")
brain <- read.csv("results\\models\\01_multichemical\\preg_average\\preg_average_brain.csv") %>% 
  mutate(out = "brain")
brain_liver <- read.csv("results\\models\\01_multichemical\\preg_average\\preg_average_brain_liver.csv") %>% 
  mutate(out = "brain_liver")

tab1 <- rbind(liver, brain, brain_liver) %>% 
  separate(X, into = c("adjustment", "exposure"), sep = "\\.") %>% 
  select(out, adjustment, exposure, est, lcl, ucl) %>% 
  mutate(exposure = factor(exposure, levels = c("rep", "hmw", "lmw")),
         out = factor(out, levels = c("brain", "liver", "brain_liver")),
         adjustment = factor(adjustment, levels = c("adj", "unadj")))

pa_volume_results <- ggplot(tab1, aes(x = est, y = exposure, shape = adjustment)) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "gray50") +
  geom_errorbar(aes(xmin = lcl, xmax = ucl),
                position = position_dodge(width = 0.6),
                width = 0.2,
                linewidth = 0.6) +
  geom_point(position = position_dodge(width = 0.6),
             size = 2) +
  facet_wrap(~ out, ncol = 3,
             labeller = labeller(out = c(
               liver = "Liver Volume",
               brain = "Brain Volume",
               brain_liver = "Brain:Liver Volume Ratio"))) +
  labs(title = "Pregnancy-Average Exposure Mixture Models",
       x = "Percent change associated with simultaneous one IQR increase in exposure mixture",
       shape = "Model") +
  theme(axis.title.y = element_blank()) + 
  scale_y_discrete(labels = c(
    lmw = "LMW Mixture",
    hmw = "HMW Mixture",
    rep = "Replacement Mixture")) +
  scale_shape_discrete(labels = c(
    adj = "Adjusted",
    unadj = "Unadjusted"),
    guide = guide_legend(reverse = TRUE)) 

ggsave("results\\figures\\04_multichemical\\forest_multichem_pavg_organ.png", pa_volume_results, width = 10, height = 4, dpi = 300)



brain_efw <- read.csv("results\\models\\01_multichemical\\preg_average\\preg_average_brain_efw.csv") %>% 
  mutate(out = "brain_efw")
brain_femur <- read.csv("results\\models\\01_multichemical\\preg_average\\preg_average_brain_femur.csv") %>% 
  mutate(out = "brain_femur")
liver_efw <- read.csv("results\\models\\01_multichemical\\preg_average\\preg_average_liver_efw.csv") %>% 
  mutate(out = "liver_efw")
liver_femur <- read.csv("results\\models\\01_multichemical\\preg_average\\preg_average_liver_femur.csv") %>% 
  mutate(out = "liver_femur")

tab2 <- rbind(brain_efw, brain_femur, liver_efw, liver_femur) %>% 
  separate(X, into = c("adjustment", "exposure"), sep = "\\.") %>% 
  select(out, adjustment, exposure, est, lcl, ucl) %>% 
  mutate(exposure = factor(exposure, levels = c("rep", "hmw", "lmw")),
         out = factor(out, levels = c("brain_efw", "brain_femur", "liver_efw", "liver_femur")),
         adjustment = factor(adjustment, levels = c("adj", "unadj")))

pa_bio_results <- ggplot(tab2, aes(x = est, y = exposure, shape = adjustment)) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "gray50") +
  geom_errorbar(aes(xmin = lcl, xmax = ucl),
                position = position_dodge(width = 0.6),
                width = 0.2,
                linewidth = 0.6) +
  geom_point(position = position_dodge(width = 0.6),
             size = 2) +
  facet_wrap(~ out, ncol = 4,
             labeller = labeller(out = c(
               brain_efw = "Brain:EFW Ratio",
               brain_femur = "Brain:Femur Ratio",
               liver_efw = "Liver:EFW Ratio",
               liver_femur = "Liver:Femur Ratio"))) +
  labs(title = "Pregnancy-Average Exposure Mixture Models",
       x = "Percent change associated with simultaneous one IQR increase in exposure mixture",
       shape = "Model") +
  theme(axis.title.y = element_blank()) + 
  scale_y_discrete(labels = c(
    lmw = "LMW Mixture",
    hmw = "HMW Mixture",
    rep = "Replacement Mixture")) +
  scale_shape_discrete(labels = c(
    adj = "Adjusted",
    unadj = "Unadjusted"),
    guide = guide_legend(reverse = TRUE)) 

ggsave("results\\figures\\04_multichemical\\forest_multichem_pavg_ratios.png", pa_bio_results, width = 11, height = 4, dpi = 300)
