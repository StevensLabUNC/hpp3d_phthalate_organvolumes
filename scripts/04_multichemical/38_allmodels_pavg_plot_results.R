library(tidyverse)

exps <- c("MEP", "ΣDnBP", "ΣDiBP", "MBzP", "MCPP", "ΣDEHP", "ΣDiNP", "MCNP", "ΣDEHTP", "ΣDINCH")

m_liver <- read.csv("results\\models\\01_multichemical\\preg_average\\preg_average_liver.csv") %>% 
  mutate(out = "liver") %>% 
  filter(!(str_detect(X, "unadj"))) %>% 
  mutate(exp = c("LMW Mixture", "HMW Mixture", "Replacement Mixture"))

m_brain <- read.csv("results\\models\\01_multichemical\\preg_average\\preg_average_brain.csv") %>% 
  mutate(out = "brain") %>% 
  filter(!(str_detect(X, "unadj"))) %>% 
  mutate(exp = c("LMW Mixture", "HMW Mixture", "Replacement Mixture"))

m_brain_liver <- read.csv("results\\models\\01_multichemical\\preg_average\\preg_average_brain_liver.csv") %>% 
  mutate(out = "brain_liver") %>% 
  filter(!(str_detect(X, "unadj"))) %>% 
  mutate(exp = c("LMW Mixture", "HMW Mixture", "Replacement Mixture"))

s_liver <- read.csv("results\\models\\02_singlechemical\\single_chemical_liver.csv") %>% 
  filter(!(str_detect(outcome, "Unadj"))) %>% 
  mutate(out = "liver",
         exp = exps) %>% 
  mutate(exp = factor(exp, levels = exps))

s_brain <- read.csv("results\\models\\02_singlechemical\\single_chemical_brain.csv") %>% 
  filter(!(str_detect(outcome, "Unadj"))) %>% 
  mutate(out = "brain",
         exp = exps) %>% 
  mutate(exp = factor(exp, levels = exps))

s_brain_liver <- read.csv("results\\models\\02_singlechemical\\single_chemical_brain_liver.csv") %>% 
  filter(!(str_detect(outcome, "Unadj"))) %>% 
  mutate(out = "brain_liver",
         exp = exps) %>% 
  mutate(exp = factor(exp, levels = exps))

tab1 <- rbind(m_liver, s_liver,
      m_brain, s_brain,
      m_brain_liver, s_brain_liver) %>% 
  mutate(exp = factor(exp, levels = c("MEP", "ΣDnBP", "ΣDiBP", "LMW Mixture", 
                                      "MBzP", "MCPP", "ΣDEHP", "ΣDiNP", "MCNP", "HMW Mixture",
                                      "ΣDEHTP", "ΣDINCH", "Replacement Mixture")),
         out = factor(out, levels = c("brain", "liver", "brain_liver")))

pa_volume_results <- ggplot(tab1, aes(x = est, y = exp)) +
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
  labs(title = "Pregnancy-Average Exposure Models, Single and Multi Chemical",
       x = "Percent change associated with simultaneous one IQR increase in exposure mixture") +
  theme(axis.title.y = element_blank()) + 
  scale_y_discrete(limits = rev(levels(tab1$exp))) 

ggsave("results\\figures\\04_multichemical\\forest_allmodels_pavg_organ.png", pa_volume_results, width = 10, height = 6, dpi = 300)


m_brain_efw <- read.csv("results\\models\\01_multichemical\\preg_average\\preg_average_brain_efw.csv") %>% 
  mutate(out = "brain_efw") %>% 
  filter(!(str_detect(X, "unadj"))) %>% 
  mutate(exp = c("LMW Mixture", "HMW Mixture", "Replacement Mixture"))

m_brain_femur <- read.csv("results\\models\\01_multichemical\\preg_average\\preg_average_brain_femur.csv") %>% 
  mutate(out = "brain_femur") %>% 
  filter(!(str_detect(X, "unadj"))) %>% 
  mutate(exp = c("LMW Mixture", "HMW Mixture", "Replacement Mixture"))

m_liver_efw <- read.csv("results\\models\\01_multichemical\\preg_average\\preg_average_liver_efw.csv") %>% 
  mutate(out = "liver_efw") %>% 
  filter(!(str_detect(X, "unadj"))) %>% 
  mutate(exp = c("LMW Mixture", "HMW Mixture", "Replacement Mixture"))

m_liver_femur <- read.csv("results\\models\\01_multichemical\\preg_average\\preg_average_liver_femur.csv") %>% 
  mutate(out = "liver_femur") %>% 
  filter(!(str_detect(X, "unadj"))) %>% 
  mutate(exp = c("LMW Mixture", "HMW Mixture", "Replacement Mixture"))

s_brain_efw <- read.csv("results\\models\\02_singlechemical\\single_chemical_brain_efw.csv") %>% 
  filter(!(str_detect(outcome, "Unadj"))) %>% 
  mutate(out = "brain_efw",
         exp = exps) %>% 
  mutate(exp = factor(exp, levels = exps))

s_brain_femur <- read.csv("results\\models\\02_singlechemical\\single_chemical_brain_femur.csv") %>% 
  filter(!(str_detect(outcome, "Unadj"))) %>% 
  mutate(out = "brain_femur",
         exp = exps) %>% 
  mutate(exp = factor(exp, levels = exps))

s_liver_efw <- read.csv("results\\models\\02_singlechemical\\single_chemical_liver_efw.csv") %>% 
  filter(!(str_detect(outcome, "Unadj"))) %>% 
  mutate(out = "liver_efw",
         exp = exps) %>% 
  mutate(exp = factor(exp, levels = exps))

s_liver_femur <- read.csv("results\\models\\02_singlechemical\\single_chemical_liver_femur.csv") %>% 
  filter(!(str_detect(outcome, "Unadj"))) %>% 
  mutate(out = "liver_femur",
         exp = exps) %>% 
  mutate(exp = factor(exp, levels = exps))

tab2 <- rbind(m_brain_efw, s_brain_efw,
              m_brain_femur, s_brain_femur,
              m_liver_efw, s_liver_efw,
              m_liver_femur, s_liver_femur) %>% 
  mutate(exp = factor(exp, levels = c("MEP", "ΣDnBP", "ΣDiBP", "LMW Mixture", 
                                      "MBzP", "MCPP", "ΣDEHP", "ΣDiNP", "MCNP", "HMW Mixture",
                                      "ΣDEHTP", "ΣDINCH", "Replacement Mixture")),
         out = factor(out, levels = c("brain_efw", "brain_femur", "liver_efw", "liver_femur")))

pa_bio_results <- ggplot(tab2, aes(x = est, y = exp)) +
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
  labs(title = "Pregnancy-Average Exposure Models, Single and Multi Chemical",
       x = "Percent change associated with simultaneous one IQR increase in exposure mixture") +
  theme(axis.title.y = element_blank()) + 
  scale_y_discrete(limits = rev(levels(tab2$exp))) 

ggsave("results\\figures\\04_multichemical\\forest_allmodels_pavg_ratios.png", pa_bio_results, width = 11, height = 6, dpi = 300)
