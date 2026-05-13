library(tidyverse)
library(reshape2)
library(gt)

raw_data_path <- Sys.getenv("RAW_DATA")

all <- read_csv(raw_data_path) %>% 
  group_by(Record) %>% 
  mutate(a_sample = as.integer(any(!is.na(hpp3d_rot30_brain_1) | !is.na(hpp3d_rot30_liver_1)))) %>% 
  ungroup() %>% 
  filter(a_sample == 1)

ind <- c("MEP",
         "MBP", "MHBP",
         "MiBP", "MHiBP",
         "MBzP",
         "MCPP",
         "MEHP", "MEHHP", "MEOHP", "MECPP",
         "MONP", "MCOP",
         "MCNP",
         "MEHHTP", "MECPTP",
         "MHiNCH", "MCOCH")

ind_exps <- all %>% 
  select(Record, visit,
         MEP,
         MBP, MHBP,
         MiBP, MHiBP,
         MBzP,
         MCPP,
         MEHP, MEHHP, MEOHP, MECPP,
         MONP, MCOP,
         MCNP,
         MEHHTP, MECPTP,
         MHiNCH, MCOCH) %>% 
  mutate(across(ind, as.character)) 

ind_long <- ind_exps %>% 
  pivot_longer(cols = all_of(ind),
               names_to = "exposure",
               values_to = "result") %>% 
  mutate(window = case_when(visit %in% c(1, 2) ~ "Early Pregnancy",
                            TRUE ~ "All Pregnancy"))

summarize_exposures <- function(data) {
  data %>% 
    group_by(exposure) %>% 
    summarize(n_obs = sum(!is.na(result)),
              n_above_lod = sum(!is.na(result) & result != "B"),
              pct_above_lod = 100 * n_above_lod / n_obs,
              .groups = "drop") %>% 
    mutate(summary = sprintf("%d (%.1f%%)", n_obs, pct_above_lod))
}

all_preg_summary <- ind_exps %>% 
  pivot_longer(cols = all_of(ind),
               names_to = "exposure",
               values_to = "result") %>% 
  summarize_exposures() %>% 
  rename(all_n_obs = n_obs,
         all_n_above_lod = n_above_lod,
         all_pct_above_lod = pct_above_lod,
         all_summary = summary)

early_summary <- ind_exps %>% 
  filter(visit %in% c(1, 2)) %>% 
  pivot_longer(cols = all_of(ind),
               names_to = "exposure",
               values_to = "result") %>% 
  summarize_exposures() %>% 
  rename(early_n_obs = n_obs,
         early_n_above_lod = n_above_lod,
         early_pct_above_lod = pct_above_lod,
         early_summary = summary)

table2 <- all_preg_summary %>% 
  select(exposure, all_summary) %>% 
  merge(early_summary %>% select(exposure, early_summary), by = "exposure")

table2 <- table2 %>% 
  mutate(group = case_when(exposure == "MEP" ~ "MEP",
                           exposure %in% c("MBP", "MHBP") ~ "ΣDnBP",
                           exposure %in% c("MiBP", "MHiBP") ~ "ΣDiBP",
                           exposure == "MBzP" ~ "MBzP",
                           exposure == "MCPP" ~ "MCPP",
                           exposure %in% c("MEHP", "MEHHP", "MEOHP", "MECPP") ~ "ΣDEHP",
                           exposure %in% c("MONP", "MCOP") ~ "ΣDiNP",
                           exposure == "MCNP" ~ "MCNP",
                           exposure %in% c("MEHHTP", "MECPTP") ~ "ΣDEHTP",
                           exposure %in% c("MHiNCH", "MCOCH") ~ "ΣDINCH")) %>% 
  arrange(group)

ind_table <- table2 %>% 
  gt(groupname_col = "group") %>% 
  cols_label(exposure = "Exposure Biomarker",
             all_summary = "All Pregnancy",
             early_summary = "Early Pregnancy") %>% 
  text_transform(locations = cells_body(columns = exposure),
                 fn = function(x) {
                   paste0("&nbsp;&nbsp;&nbsp;", x)
                 }) %>% 
  fmt_markdown(columns = exposure) %>% 
  tab_source_note("Cells show number observed and percent above the limit of detection")

gtsave(ind_table, "results\\tables\\02_exposure\\table_exposure_lod.html")
