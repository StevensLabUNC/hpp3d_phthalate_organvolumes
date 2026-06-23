library(tidyverse)
library(gt)

liver <- read.csv("results\\models\\06_sensitivities\\coadjustment_liver.csv") %>% 
  mutate(out = "liver")
brain <- read.csv("results\\models\\06_sensitivities\\coadjustment_brain.csv") %>% 
  mutate(out = "brain")
brain_liver <- read.csv("results\\models\\06_sensitivities\\coadjustment_brain_liver.csv") %>% 
  mutate(out = "brain_liver")
brain_efw <- read.csv("results\\models\\06_sensitivities\\coadjustment_brain_efw.csv") %>% 
  mutate(out = "brain_efw")
brain_femur <- read.csv("results\\models\\06_sensitivities\\coadjustment_brain_femur.csv") %>% 
  mutate(out = "brain_femur")
liver_efw <- read.csv("results\\models\\06_sensitivities\\coadjustment_liver_efw.csv") %>% 
  mutate(out = "liver_efw")
liver_femur <- read.csv("results\\models\\06_sensitivities\\coadjustment_liver_femur.csv") %>% 
  mutate(out = "liver_femur")

pa <- rbind(liver, brain, brain_liver, brain_efw, brain_femur, liver_efw, liver_femur) %>% 
  separate(X, into = c("adjustment", "co", "exposure"), sep = "\\.") %>% 
  select(out, adjustment, exposure, est, lcl, ucl) %>% 
  mutate(exposure = factor(exposure, levels = c("lmw", "hmw", "rep"), 
                           labels = c("LMW Mixture", "HMW Mixture", "Replacement Mixture")),
         out = factor(out, levels = c("brain", "liver", "brain_liver", "brain_efw", "brain_femur", "liver_efw", "liver_femur"),
                      labels = c("Brain Volume", "Liver Volume", "Brain:Liver Ratio", "Brain:EFW Ratio", "Brain:Femur Ratio", "Liver:EFW Ratio", "Liver:Femur Ratio"))) %>% 
  mutate(result = sprintf("%.2f (%.2f, %.2f)", est, lcl, ucl)) %>% 
  select(out, exposure, result) %>% 
  pivot_wider(names_from = exposure,
              values_from = result)

pa_table <- pa %>% 
  gt(groupname_col = "out") %>% 
  tab_header(title = "Pregnancy-Average Results, Coadjusted for Other Exposures") %>% 
  tab_options(heading.align = "left") %>% 
  cols_label(`LMW Mixture` = "LMW Mixture",
             `HMW Mixture` = "HMW Mixture",
             `Replacement Mixture` = "Replacement Mixture") %>% 
  tab_stubhead(label = "Model") %>% 
  tab_style(style = cell_text(weight = "bold"),
            locations = cells_row_groups()) %>% 
  text_transform(location = cells_stub(),
                 fn = function(x) paste0("&nbsp;&nbsp;&nbsp;", x)) %>% 
  tab_source_note(source_note = "Point estimates for percent change associated with doubling of exposure mixture and 95% CI")

gtsave(pa_table, "results\\tables\\08_sensitivities\\table_multichem_coadjustment_results.html")
