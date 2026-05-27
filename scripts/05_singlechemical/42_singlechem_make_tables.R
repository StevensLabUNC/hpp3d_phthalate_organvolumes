library(tidyverse)
library(gt)

exps <- c("MEP", "ΣDnBP", "ΣDiBP", "MBzP", "MCPP", "ΣDEHP", "ΣDiNP", "MCNP", "ΣDEHTP", "ΣDINCH")

liver <- read.csv("results\\models\\02_singlechemical\\single_chemical_liver.csv") %>% 
  mutate(out = "liver",
         adjustment = rep(c("unadj", "adj"), 10),
         exp = rep(exps, each = 2)) %>% 
  mutate(exp = factor(exp, levels = exps))
brain <- read.csv("results\\models\\02_singlechemical\\single_chemical_brain.csv") %>% 
  mutate(out = "brain",
         adjustment = rep(c("unadj", "adj"), 10),
         exp = rep(exps, each = 2)) %>% 
  mutate(exp = factor(exp, levels = exps))
brain_liver <- read.csv("results\\models\\02_singlechemical\\single_chemical_brain_liver.csv") %>% 
  mutate(out = "brain_liver",
         adjustment = rep(c("unadj", "adj"), 10),
         exp = rep(exps, each = 2)) %>% 
  mutate(exp = factor(exp, levels = exps))
brain_efw <- read.csv("results\\models\\02_singlechemical\\single_chemical_brain_efw.csv") %>% 
  mutate(out = "brain_efw",
         adjustment = rep(c("unadj", "adj"), 10),
         exp = rep(exps, each = 2)) %>% 
  mutate(exp = factor(exp, levels = exps))
brain_femur <- read.csv("results\\models\\02_singlechemical\\single_chemical_brain_femur.csv") %>% 
  mutate(out = "brain_femur",
         adjustment = rep(c("unadj", "adj"), 10),
         exp = rep(exps, each = 2)) %>% 
  mutate(exp = factor(exp, levels = exps))
liver_efw <- read.csv("results\\models\\02_singlechemical\\single_chemical_liver_efw.csv") %>% 
  mutate(out = "liver_efw",
         adjustment = rep(c("unadj", "adj"), 10),
         exp = rep(exps, each = 2)) %>% 
  mutate(exp = factor(exp, levels = exps))
liver_femur <- read.csv("results\\models\\02_singlechemical\\single_chemical_liver_femur.csv") %>% 
  mutate(out = "liver_femur",
         adjustment = rep(c("unadj", "adj"), 10),
         exp = rep(exps, each = 2)) %>% 
  mutate(exp = factor(exp, levels = exps))


res <- rbind(liver, brain, brain_liver, brain_efw, brain_femur, liver_efw, liver_femur) %>% 
  select(out, adjustment, exp, est, lcl, ucl) %>% 
  mutate(out = factor(out, levels = c("brain", "liver", "brain_liver", "brain_efw", "brain_femur", "liver_efw", "liver_femur"),
                      labels = c("Brain Volume", "Liver Volume", "Brain:Liver Ratio", "Brain:EFW Ratio", "Brain:Femur Ratio", "Liver:EFW Ratio", "Liver:Femur Ratio")),
         adjustment = factor(adjustment, levels = c("unadj", "adj"),
                             labels = c("Unadjusted", "Adjusted"))) %>% 
  mutate(result = sprintf("%.2f (%.2f, %.2f)", est, lcl, ucl)) %>% 
  select(out, adjustment, exp, result) %>% 
  pivot_wider(names_from = exp,
              values_from = result)

single_table <- res %>% 
  gt(groupname_col = "out", rowname_col = "adjustment") %>% 
  tab_header(title = "Single Chemical Pregnancy-Average Results") %>% 
  tab_options(heading.align = "left") %>% 
  tab_stubhead(label = "Model") %>% 
  tab_style(style = cell_text(weight = "bold"),
            locations = cells_row_groups()) %>% 
  text_transform(location = cells_stub(),
                 fn = function(x) paste0("&nbsp;&nbsp;&nbsp;", x)) %>% 
  fmt_markdown(columns = adjustment) %>% 
  tab_source_note(source_note = "Point estimates for percent change associated simultaneous one IQR increase in exposure biomarker and 95% CI")

gtsave(single_table, "results\\tables\\04_singlechemical\\table_singlechem_results.html")
