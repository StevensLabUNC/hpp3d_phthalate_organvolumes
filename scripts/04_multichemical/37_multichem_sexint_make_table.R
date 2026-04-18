library(tidyverse)
library(gt)

liver.int <- read.csv("results\\models\\01_multichemical\\sex_interaction\\sex_interaction_liver.csv") %>% 
  mutate(out = "liver",
         adjustment = rep(c("unadj", "adj"), 3),
         exposure = rep(c("lmw", "hmw", "rep"), each = 2)) %>% 
  rename(pval = `X.1`)
brain.int <- read.csv("results\\models\\01_multichemical\\sex_interaction\\sex_interaction_brain.csv") %>% 
  mutate(out = "brain",
         adjustment = rep(c("unadj", "adj"), 3),
         exposure = rep(c("lmw", "hmw", "rep"), each = 2)) %>% 
  rename(pval = `X.1`)
brain_liver.int <- read.csv("results\\models\\01_multichemical\\sex_interaction\\sex_interaction_brain_liver.csv") %>% 
  mutate(out = "brain_liver",
         adjustment = rep(c("unadj", "adj"), 3),
         exposure = rep(c("lmw", "hmw", "rep"), each = 2)) %>% 
  rename(pval = `X.1`)
brain_efw.int <- read.csv("results\\models\\01_multichemical\\sex_interaction\\sex_interaction_brain_efw.csv") %>% 
  mutate(out = "brain_efw",
         adjustment = rep(c("unadj", "adj"), 3),
         exposure = rep(c("lmw", "hmw", "rep"), each = 2)) %>% 
  rename(pval = `X.1`)
brain_femur.int <- read.csv("results\\models\\01_multichemical\\sex_interaction\\sex_interaction_brain_femur.csv") %>% 
  mutate(out = "brain_femur",
         adjustment = rep(c("unadj", "adj"), 3),
         exposure = rep(c("lmw", "hmw", "rep"), each = 2)) %>% 
  rename(pval = `X.1`)
liver_efw.int <- read.csv("results\\models\\01_multichemical\\sex_interaction\\sex_interaction_liver_efw.csv") %>% 
  mutate(out = "liver_efw",
         adjustment = rep(c("unadj", "adj"), 3),
         exposure = rep(c("lmw", "hmw", "rep"), each = 2)) %>% 
  rename(pval = `X.1`)
liver_femur.int <- read.csv("results\\models\\01_multichemical\\sex_interaction\\sex_interaction_liver_femur.csv") %>% 
  mutate(out = "liver_femur",
         adjustment = rep(c("unadj", "adj"), 3),
         exposure = rep(c("lmw", "hmw", "rep"), each = 2)) %>% 
  rename(pval = `X.1`)

int <- rbind(liver.int, brain.int, brain_liver.int, brain_efw.int, brain_femur.int, liver_efw.int, liver_femur.int) %>% 
  select(out, adjustment, exposure, pval) %>% 
  mutate(exposure = factor(exposure, levels = c("lmw", "hmw", "rep"), 
                           labels = c("LMW Mixture", "HMW Mixture", "Replacement Mixture")),
         out = factor(out, levels = c("brain", "liver", "brain_liver", "brain_efw", "brain_femur", "liver_efw", "liver_femur"),
                      labels = c("Brain Volume", "Liver Volume", "Brain:Liver Ratio", "Brain:EFW Ratio", "Brain:Femur Ratio", "Liver:EFW Ratio", "Liver:Femur Ratio")),
         adjustment = factor(adjustment, levels = c("unadj", "adj"),
                             labels = c("Unadjusted", "Adjusted"))) %>% 
  mutate(result = sprintf("%.3f", pval)) %>% 
  select(out, adjustment, exposure, result) %>% 
  pivot_wider(names_from = exposure,
              values_from = result)

int_table <- int %>% 
  gt(groupname_col = "out", rowname_col = "adjustment") %>% 
  tab_header(title = "Pregnancy-Average, Sex Interaction Results") %>% 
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
  tab_source_note(source_note = "P-values for sex interaction")

gtsave(int_table, "results\\tables\\03_multichemical\\table_multichem_sex_interaction.html")