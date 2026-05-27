library(tidyverse)

exps <- c("MEP", "ΣDnBP", "ΣDiBP", "MBzP", "MCPP", "ΣDEHP", "ΣDiNP", "MCNP", "ΣDEHTP", "ΣDINCH")

m_liver <- read.csv("results\\models\\04_complete_case\\complete_case_multichem_liver.csv") %>% 
  mutate(out = "liver") %>% 
  mutate(exp = c("LMW Mixture", "HMW Mixture", "Replacement Mixture"))

m_brain <- read.csv("results\\models\\04_complete_case\\complete_case_multichem_brain.csv") %>% 
  mutate(out = "brain") %>% 
  mutate(exp = c("LMW Mixture", "HMW Mixture", "Replacement Mixture"))

m_brain_liver <- read.csv("results\\models\\04_complete_case\\complete_case_multichem_brain_liver.csv") %>% 
  mutate(out = "brain_liver") %>% 
  mutate(exp = c("LMW Mixture", "HMW Mixture", "Replacement Mixture"))

s_liver <- read.csv("results\\models\\04_complete_case\\complete_case_single_chemical_liver.csv") %>% 
  mutate(out = "liver",
         exp = exps) %>% 
  mutate(exp = factor(exp, levels = exps))

s_brain <- read.csv("results\\models\\04_complete_case\\complete_case_single_chemical_brain.csv") %>% 
  mutate(out = "brain",
         exp = exps) %>% 
  mutate(exp = factor(exp, levels = exps))

s_brain_liver <- read.csv("results\\models\\04_complete_case\\complete_case_single_chemical_brain_liver.csv") %>% 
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

comp_results <- ggplot(tab1, aes(x = est, y = exp)) +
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
  labs(title = "Complete Case Models, Single and Multi Chemical",
       subtitle = "Sample sizes: Brain n = 394; Liver n = 425; Brain:Liver n = 344",
       x = "Percent change associated with one IQR increase in exposure (mixture)") +
  theme(axis.title.y = element_blank()) + 
  scale_y_discrete(limits = rev(levels(tab1$exp))) 

ggsave("results\\figures\\07_complete_case\\forest_allmodels_complete_case.png", comp_results, width = 10, height = 6, dpi = 300)

