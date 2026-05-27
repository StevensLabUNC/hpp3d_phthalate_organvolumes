library(tidyverse)
library(gt)

liver <- read.csv("results\\models\\01_multichemical\\preg_average\\preg_average_liver.csv") %>% 
  mutate(out = "liver")
brain <- read.csv("results\\models\\01_multichemical\\preg_average\\preg_average_brain.csv") %>% 
  mutate(out = "brain")
brain_liver <- read.csv("results\\models\\01_multichemical\\preg_average\\preg_average_brain_liver.csv") %>% 
  mutate(out = "brain_liver")
brain_efw <- read.csv("results\\models\\01_multichemical\\preg_average\\preg_average_brain_efw.csv") %>% 
  mutate(out = "brain_efw")
brain_femur <- read.csv("results\\models\\01_multichemical\\preg_average\\preg_average_brain_femur.csv") %>% 
  mutate(out = "brain_femur")
liver_efw <- read.csv("results\\models\\01_multichemical\\preg_average\\preg_average_liver_efw.csv") %>% 
  mutate(out = "liver_efw")
liver_femur <- read.csv("results\\models\\01_multichemical\\preg_average\\preg_average_liver_femur.csv") %>% 
  mutate(out = "liver_femur")

pa <- rbind(liver, brain, brain_liver, brain_efw, brain_femur, liver_efw, liver_femur) %>% 
  separate(X, into = c("adjustment", "exposure"), sep = "\\.") %>% 
  select(out, adjustment, exposure, est, lcl, ucl) %>% 
  mutate(exposure = factor(exposure, levels = c("lmw", "hmw", "rep"), 
                           labels = c("LMW Mixture", "HMW Mixture", "Replacement Mixture")),
         out = factor(out, levels = c("brain", "liver", "brain_liver", "brain_efw", "brain_femur", "liver_efw", "liver_femur"),
                      labels = c("Brain Volume", "Liver Volume", "Brain:Liver Ratio", "Brain:EFW Ratio", "Brain:Femur Ratio", "Liver:EFW Ratio", "Liver:Femur Ratio")),
         adjustment = factor(adjustment, levels = c("unadj", "adj"),
                             labels = c("Unadjusted", "Adjusted"))) %>% 
  mutate(result = sprintf("%.2f (%.2f, %.2f)", est, lcl, ucl)) %>% 
  select(out, adjustment, exposure, result) %>% 
  pivot_wider(names_from = exposure,
              values_from = result)

pa_table <- pa %>% 
  gt(groupname_col = "out", rowname_col = "adjustment") %>% 
  tab_header(title = "Pregnancy-Average Results") %>% 
  tab_options(heading.align = "left") %>% 
  cols_label(adjustment = "",
             `LMW Mixture` = "LMW Mixture",
             `HMW Mixture` = "HMW Mixture",
             `Replacement Mixture` = "Replacement Mixture") %>% 
  tab_stubhead(label = "Model") %>% 
  tab_style(style = cell_text(weight = "bold"),
            locations = cells_row_groups()) %>% 
  text_transform(location = cells_stub(),
                 fn = function(x) paste0("&nbsp;&nbsp;&nbsp;", x)) %>% 
  fmt_markdown(columns = adjustment) %>% 
  tab_source_note(source_note = "Point estimates for percent change associated simultaneous one IQR increase in exposure mixture and 95% CI")

gtsave(pa_table, "results\\tables\\03_multichemical\\table_multichem_pavg_results.html")



liver.t1 <- read.csv("results\\models\\01_multichemical\\trimester1\\tri1_liver.csv") %>% 
  mutate(out = "liver")
brain.t1 <- read.csv("results\\models\\01_multichemical\\trimester1\\tri1_brain.csv") %>% 
  mutate(out = "brain")
brain_liver.t1 <- read.csv("results\\models\\01_multichemical\\trimester1\\tri1_brain_liver.csv") %>% 
  mutate(out = "brain_liver")
brain_efw.t1 <- read.csv("results\\models\\01_multichemical\\trimester1\\tri1_brain_efw.csv") %>% 
  mutate(out = "brain_efw")
brain_femur.t1 <- read.csv("results\\models\\01_multichemical\\trimester1\\tri1_brain_femur.csv") %>% 
  mutate(out = "brain_femur")
liver_efw.t1 <- read.csv("results\\models\\01_multichemical\\trimester1\\tri1_liver_efw.csv") %>% 
  mutate(out = "liver_efw")
liver_femur.t1 <- read.csv("results\\models\\01_multichemical\\trimester1\\tri1_liver_femur.csv") %>% 
  mutate(out = "liver_femur")

t1 <- rbind(liver.t1, brain.t1, brain_liver.t1, brain_efw.t1, brain_femur.t1, liver_efw.t1, liver_femur.t1) %>% 
  separate(X, into = c("adjustment", "exposure"), sep = "\\.") %>% 
  select(out, adjustment, exposure, est, lcl, ucl) %>% 
  mutate(exposure = factor(exposure, levels = c("lmw", "hmw", "rep"), 
                           labels = c("LMW Mixture", "HMW Mixture", "Replacement Mixture")),
         out = factor(out, levels = c("brain", "liver", "brain_liver", "brain_efw", "brain_femur", "liver_efw", "liver_femur"),
                      labels = c("Brain Volume", "Liver Volume", "Brain:Liver Ratio", "Brain:EFW Ratio", "Brain:Femur Ratio", "Liver:EFW Ratio", "Liver:Femur Ratio")),
         adjustment = factor(adjustment, levels = c("unadj", "adj"),
                             labels = c("Unadjusted", "Adjusted"))) %>% 
  mutate(result = sprintf("%.2f (%.2f, %.2f)", est, lcl, ucl)) %>% 
  select(out, adjustment, exposure, result) %>% 
  pivot_wider(names_from = exposure,
              values_from = result)

t1_table <- t1 %>% 
  gt(groupname_col = "out", rowname_col = "adjustment") %>% 
  tab_header(title = "Early Pregnancy Results") %>% 
  tab_options(heading.align = "left") %>% 
  cols_label(adjustment = "",
             `LMW Mixture` = "LMW Mixture",
             `HMW Mixture` = "HMW Mixture",
             `Replacement Mixture` = "Replacement Mixture") %>% 
  tab_stubhead(label = "Model") %>% 
  tab_style(style = cell_text(weight = "bold"),
            locations = cells_row_groups()) %>% 
  text_transform(location = cells_stub(),
                 fn = function(x) paste0("&nbsp;&nbsp;&nbsp;", x)) %>% 
  fmt_markdown(columns = adjustment) %>% 
  tab_source_note(source_note = "Point estimates for percent change associated simultaneous one IQR increase in exposure mixture and 95% CI")

gtsave(t1_table, "results\\tables\\03_multichemical\\table_multichem_t1_results.html")

