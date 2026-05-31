library(tidyverse)
library(gt)

liver_lmw <- read.csv("results\\models\\05_mixture_interaction\\mix_interaction_liver_hmw_lmw.csv")
liver_rep <- read.csv("results\\models\\05_mixture_interaction\\mix_interaction_liver_hmw_rep.csv")
brain_liver_lmw <- read.csv("results\\models\\05_mixture_interaction\\mix_interaction_brain_liver_hmw_lmw.csv")
brain_liver_rep <- read.csv("results\\models\\05_mixture_interaction\\mix_interaction_brain_liver_hmw_rep.csv")
liver_efw_lmw <- read.csv("results\\models\\05_mixture_interaction\\mix_interaction_liver_efw_hmw_lmw.csv")
liver_efw_rep <- read.csv("results\\models\\05_mixture_interaction\\mix_interaction_liver_efw_hmw_rep.csv")
liver_femur_lmw <- read.csv("results\\models\\05_mixture_interaction\\mix_interaction_liver_femur_hmw_lmw.csv")
liver_femur_rep <- read.csv("results\\models\\05_mixture_interaction\\mix_interaction_liver_femur_hmw_rep.csv")

int <- rbind(liver_lmw, liver_rep,
             brain_liver_lmw, brain_liver_rep,
             liver_efw_lmw, liver_efw_rep,
             liver_femur_lmw, liver_femur_rep) %>% 
  filter(str_detect(label, ":") == TRUE) %>% 
  select(outcome, label, adj, pval) %>% 
  mutate(pval = round(pval, 3),
         outcome = case_when(outcome == "log_liver" ~ "Liver Volume",
                             outcome == "log_brain_liver" ~ "Brain:Liver Ratio",
                             outcome == "log_liver_efw" ~ "Liver:EFW Ratio",
                             outcome == "log_liver_femur" ~ "Liver:Femur Ratio"),
         label = case_when(label == "preg_log_hmw : preg_log_lmw" ~ "HMW Mixture : LMW Mixture",
                           label == "preg_log_hmw : preg_log_rep" ~ "HMW Mixture : Replacement Mixture"),
         adj = case_when(adj == "unadj" ~ "Unadjusted",
                         adj == "adj" ~ "Adjusted")) %>% 
  pivot_wider(names_from = label, values_from = pval)

int_table <- int %>% 
  gt(groupname_col = "outcome", rowname_col = "adj") %>% 
  tab_header(title = "Mixture-Mixture Interaction Results") %>% 
  tab_options(heading.align = "left") %>% 
  cols_label(adj = "") %>% 
  tab_stubhead(label = "Model") %>% 
  tab_style(style = cell_text(weight = "bold"),
            locations = cells_row_groups()) %>% 
  text_transform(location = cells_stub(),
                 fn = function(x) paste0("&nbsp;&nbsp;&nbsp;", x)) %>% 
  fmt_markdown(columns = adj) %>% 
  tab_source_note(source_note = "P-values for mixture-mixture interaction")

gtsave(int_table, "results\\tables\\07_mixture_interaction\\table_mixture_interaction.html")
