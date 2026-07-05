library(tidyverse)
library(gt)

exps <- c("MEP", "ΣDnBP", "ΣDiBP", "MBzP", "MCPP", "ΣDEHP", "ΣDiNP", "MCNP", "ΣDEHTP", "ΣDINCH")

liver <- read.csv("results\\models\\04_complete_case\\complete_case_multichem_liver.csv") %>% 
  mutate(out = "liver",
         adjustment = "adj",
         exposure = c("lmw", "hmw", "rep"))

brain <- read.csv("results\\models\\04_complete_case\\complete_case_multichem_brain.csv") %>% 
  mutate(out = "brain",
         adjustment = "adj",
         exposure = c("lmw", "hmw", "rep"))

brain_liver <- read.csv("results\\models\\04_complete_case\\complete_case_multichem_brain_liver.csv") %>% 
  mutate(out = "brain_liver",
         adjustment = "adj",
         exposure = c("lmw", "hmw", "rep"))

liver_efw <- read.csv("results\\models\\04_complete_case\\complete_case_multichem_liver_efw.csv") %>% 
  mutate(out = "liver_efw",
         adjustment = "adj",
         exposure = c("lmw", "hmw", "rep"))

liver_femur <- read.csv("results\\models\\04_complete_case\\complete_case_multichem_liver_femur.csv") %>% 
  mutate(out = "liver_femur",
         adjustment = "adj",
         exposure = c("lmw", "hmw", "rep"))

brain_efw <- read.csv("results\\models\\04_complete_case\\complete_case_multichem_brain_efw.csv") %>% 
  mutate(out = "brain_efw",
         adjustment = "adj",
         exposure = c("lmw", "hmw", "rep"))

brain_femur <- read.csv("results\\models\\04_complete_case\\complete_case_multichem_brain_femur.csv") %>% 
  mutate(out = "brain_femur",
         adjustment = "adj",
         exposure = c("lmw", "hmw", "rep"))

comp <- rbind(liver, brain, brain_liver, liver_efw, liver_femur, brain_efw, brain_femur) %>% 
  select(out, adjustment, exposure, est, lcl, ucl) %>% 
  mutate(exposure = factor(exposure, levels = c("lmw", "hmw", "rep"), 
                           labels = c("LMW Mixture", "HMW Mixture", "Replacement Mixture")),
         out = factor(out, levels = c("brain", "liver", "brain_liver", 
                                      "liver_efw", "liver_femur", "brain_efw", "brain_femur"),
                      labels = c("Brain Volume", "Liver Volume", "Brain:Liver Ratio",
                                 "Liver:EFW Ratio", "Liver:Femur Ratio", "Brain:EFW Ratio", "Brain:Femur Ratio")),
         adjustment = factor(adjustment, levels = c("adj"),
                             labels = c("Adjusted"))) %>% 
  mutate(result = sprintf("%.2f (%.2f, %.2f)", est, lcl, ucl)) %>% 
  select(out, adjustment, exposure, result) %>% 
  pivot_wider(names_from = exposure,
              values_from = result)

comp_table <- comp %>% 
  gt(groupname_col = "out", rowname_col = "adjustment") %>% 
  tab_header(title = "Multichemical Complete Case Results") %>% 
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
  tab_source_note(source_note = "Point estimates for percent change associated with doubling of exposure mixture and 95% CI.
                  Sample sizes: Brain n = 394; Liver n = 425; Brain:Liver n = 344")

gtsave(comp_table, "results\\tables\\06_complete_case\\table_multichem_complete_case_results.html")


s_liver <- read.csv("results\\models\\04_complete_case\\complete_case_single_chemical_liver.csv") %>% 
  mutate(out = "liver",
         adjustment = rep(c("adj"), 10),
         exp = exps) %>% 
  mutate(exp = factor(exp, levels = exps))

s_brain <- read.csv("results\\models\\04_complete_case\\complete_case_single_chemical_brain.csv") %>% 
  mutate(out = "brain",
         adjustment = rep(c("adj"), 10),
         exp = exps) %>% 
  mutate(exp = factor(exp, levels = exps))
  
s_brain_liver <- read.csv("results\\models\\04_complete_case\\complete_case_single_chemical_brain_liver.csv") %>% 
  mutate(out = "brain_liver",
         adjustment = rep(c("adj"), 10),
         exp = exps) %>% 
  mutate(exp = factor(exp, levels = exps))

s_liver_efw <- read.csv("results\\models\\04_complete_case\\complete_case_single_chemical_liver_efw.csv") %>% 
  mutate(out = "liver_efw",
         adjustment = rep(c("adj"), 10),
         exp = exps) %>% 
  mutate(exp = factor(exp, levels = exps))

s_liver_femur <- read.csv("results\\models\\04_complete_case\\complete_case_single_chemical_liver_femur.csv") %>% 
  mutate(out = "liver_femur",
         adjustment = rep(c("adj"), 10),
         exp = exps) %>% 
  mutate(exp = factor(exp, levels = exps))

s_brain_efw <- read.csv("results\\models\\04_complete_case\\complete_case_single_chemical_brain_efw.csv") %>% 
  mutate(out = "brain_efw",
         adjustment = rep(c("adj"), 10),
         exp = exps) %>% 
  mutate(exp = factor(exp, levels = exps))

s_brain_femur <- read.csv("results\\models\\04_complete_case\\complete_case_single_chemical_brain_femur.csv") %>% 
  mutate(out = "brain_femur",
         adjustment = rep(c("adj"), 10),
         exp = exps) %>% 
  mutate(exp = factor(exp, levels = exps))

res <- rbind(s_liver, s_brain, s_brain_liver,
             s_liver_efw, s_liver_femur, s_brain_efw, s_brain_femur) %>% 
  select(out, adjustment, exp, est, lcl, ucl) %>% 
  mutate(out = factor(out, levels = c("brain", "liver", "brain_liver",
                                      "liver_efw", "liver_femur", "brain_efw", "brain_femur"),
                      labels = c("Brain Volume", "Liver Volume", "Brain:Liver Ratio",
                                 "Liver:EFW Ratio", "Liver:Femur Ratio", "Brain:EFW Ratio", "Brain:Femur Ratio")),
         adjustment = factor(adjustment, levels = c("adj"),
                             labels = c("Adjusted"))) %>% 
  mutate(result = sprintf("%.2f (%.2f, %.2f)", est, lcl, ucl)) %>% 
  select(out, adjustment, exp, result) %>% 
  pivot_wider(names_from = exp,
              values_from = result)

single_table <- res %>% 
  gt(groupname_col = "out", rowname_col = "adjustment") %>% 
  tab_header(title = "Single Chemical Complete Case Results") %>% 
  tab_options(heading.align = "left") %>% 
  tab_stubhead(label = "Model") %>% 
  tab_style(style = cell_text(weight = "bold"),
            locations = cells_row_groups()) %>% 
  text_transform(location = cells_stub(),
                 fn = function(x) paste0("&nbsp;&nbsp;&nbsp;", x)) %>% 
  fmt_markdown(columns = adjustment) %>% 
  tab_source_note(source_note = "Point estimates for percent change associated with doubling of exposure mixture and 95% CI.
                  Sample sizes: Brain n = 394; Liver n = 425; Brain:Liver n = 344")

gtsave(single_table, "results\\tables\\06_complete_case\\table_singlechem_complete_case_results.html")
