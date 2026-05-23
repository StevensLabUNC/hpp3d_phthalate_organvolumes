library(tidyverse)

data <- read.csv("derived_data\\cleaned_dataset.csv") %>% 
  filter(visit %in% c(1, 7))

v1 <- data %>% 
  filter(visit == 1)

v7 <- data %>% 
  filter(visit == 7)

corrs <- data.frame(vars = rep(c("Liver:EFW",
                             "Liver:Femur",
                             "Liver:Head",
                             "Liver:Ab",
                             "Brain:EFW",
                             "Brain:Femur",
                             "Brain:Head",
                             "Brain:Ab"), 2),
                    visit = c(rep(1, 8), rep(7, 8)),
                    corr = NA)

corrs[1, "corr"] <- cor(v1$log_liver, log2(v1$bio_efw), use = "complete.obs")
corrs[2, "corr"] <- cor(v1$log_liver, v1$bio_femurlength, use = "complete.obs")
corrs[3, "corr"] <- cor(v1$log_liver, v1$bio_headcircumf, use = "complete.obs")
corrs[4, "corr"] <- cor(v1$log_liver, v1$bio_abcircumf, use = "complete.obs")
corrs[5, "corr"] <- cor(v1$log_brain, log2(v1$bio_efw), use = "complete.obs")
corrs[6, "corr"] <- cor(v1$log_brain, v1$bio_femurlength, use = "complete.obs")
corrs[7, "corr"] <- cor(v1$log_brain, v1$bio_headcircumf, use = "complete.obs")
corrs[8, "corr"] <- cor(v1$log_brain, v1$bio_abcircumf, use = "complete.obs")
corrs[9, "corr"] <- cor(v7$log_liver, log2(v7$bio_efw), use = "complete.obs")
corrs[10, "corr"] <- cor(v7$log_liver, v7$bio_femurlength, use = "complete.obs")
corrs[11, "corr"] <- cor(v7$log_liver, v7$bio_headcircumf, use = "complete.obs")
corrs[12, "corr"] <- cor(v7$log_liver, v7$bio_abcircumf, use = "complete.obs")
corrs[13, "corr"] <- cor(v7$log_brain, log2(v7$bio_efw), use = "complete.obs")
corrs[14, "corr"] <- cor(v7$log_brain, v7$bio_femurlength, use = "complete.obs")
corrs[15, "corr"] <- cor(v7$log_brain, v7$bio_headcircumf, use = "complete.obs")
corrs[16, "corr"] <- cor(v7$log_brain, v7$bio_abcircumf, use = "complete.obs")

write.csv(corrs, "results\\tables\\01_descriptive\\organ_biometric_correlations.csv")
