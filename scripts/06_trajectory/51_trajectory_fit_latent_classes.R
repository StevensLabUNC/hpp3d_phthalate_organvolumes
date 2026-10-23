library(lcmm)
library(tidyverse)

set.seed(13)

imp_data <- read.csv("derived_data\\imputed_dataset.csv") %>%
  filter(.imp == 0) %>% 
  filter(visit %in% c(1, 4, 5, 7)) %>% 
  mutate(brain = 2^(log_brain),
         liver = 2^(log_liver),
         efw = 2^(log_efw))

## G = 1
mbrain1 <- hlme(log_brain ~ ga_us + ga_sq + sex_nb,
                subject = "Record",
                data = imp_data)

mliver1 <- hlme(log_liver ~ ga_us + ga_sq + sex_nb,
                subject = "Record",
                data = imp_data)

mefw1 <- hlme(log_efw ~ ga_us + ga_sq + sex_nb,
              subject = "Record",
              data = imp_data)

mm1 <- mpjlcmm(list(mbrain1, mliver1, mefw1),
               subject = "Record",
               data = imp_data,
               ng = 1)

## G = 2
mbrain2 <- hlme(log_brain ~ ga_us + ga_sq + sex_nb,
                subject = "Record",
                data = imp_data,
                ng = 2, B = mbrain1,
                mixture =~ ga_us + ga_sq,
                maxiter = 0)

mliver2 <- hlme(log_liver ~ ga_us + ga_sq + sex_nb,
                subject = "Record",
                data = imp_data,
                ng = 2, B = mliver1,
                mixture =~ ga_us + ga_sq,
                maxiter = 0)

mefw2 <- hlme(log_efw ~ ga_us + ga_sq + sex_nb,
              subject = "Record",
              data = imp_data,
              ng = 2, B = mefw1,
              mixture =~ ga_us + ga_sq,
              maxiter = 0)

mm2 <- gridsearch(mpjlcmm(list(mbrain2, mliver2, mefw2),
                          subject = "Record",
                          data = imp_data,
                          ng = 2),
                  minit = mm1, rep = 20, maxiter = 20)

## G = 3
mbrain3 <- hlme(log_brain ~ ga_us + ga_sq + sex_nb,
                subject = "Record",
                data = imp_data,
                ng = 3, B = mbrain1,
                mixture =~ ga_us + ga_sq,
                maxiter = 0)

mliver3 <- hlme(log_liver ~ ga_us + ga_sq + sex_nb,
                subject = "Record",
                data = imp_data,
                ng = 3, B = mliver1,
                mixture =~ ga_us + ga_sq,
                maxiter = 0)

mefw3 <- hlme(log_efw ~ ga_us + ga_sq + sex_nb,
              subject = "Record",
              data = imp_data,
              ng = 3, B = mefw1,
              mixture =~ ga_us + ga_sq,
              maxiter = 0)

mm3 <- gridsearch(mpjlcmm(list(mbrain3, mliver3, mefw3),
                          subject = "Record",
                          data = imp_data,
                          ng = 3),
                  minit = mm1, rep = 20, maxiter = 20)

## G = 4
mbrain4 <- hlme(log_brain ~ ga_us + ga_sq + sex_nb,
                subject = "Record",
                data = imp_data,
                ng = 4, B = mbrain1,
                mixture =~ ga_us + ga_sq,
                maxiter = 0)

mliver4 <- hlme(log_liver ~ ga_us + ga_sq + sex_nb,
                subject = "Record",
                data = imp_data,
                ng = 4, B = mliver1,
                mixture =~ ga_us + ga_sq,
                maxiter = 0)

mefw4 <- hlme(log_efw ~ ga_us + ga_sq + sex_nb,
              subject = "Record",
              data = imp_data,
              ng = 4, B = mefw1,
              mixture =~ ga_us + ga_sq,
              maxiter = 0)

mm4 <- gridsearch(mpjlcmm(list(mbrain4, mliver4, mefw4),
                          subject = "Record",
                          data = imp_data,
                          ng = 4),
                  minit = mm1, rep = 20, maxiter = 20)

## G = 5
mbrain5 <- hlme(log_brain ~ ga_us + ga_sq + sex_nb,
                subject = "Record",
                data = imp_data,
                ng = 5, B = mbrain1,
                mixture =~ ga_us + ga_sq,
                maxiter = 0)

mliver5 <- hlme(log_liver ~ ga_us + ga_sq + sex_nb,
                subject = "Record",
                data = imp_data,
                ng = 5, B = mliver1,
                mixture =~ ga_us + ga_sq,
                maxiter = 0)

mefw5 <- hlme(log_efw ~ ga_us + ga_sq + sex_nb,
              subject = "Record",
              data = imp_data,
              ng = 5, B = mefw1,
              mixture =~ ga_us + ga_sq,
              maxiter = 0)

mm5 <- gridsearch(mpjlcmm(list(mbrain5, mliver5, mefw5),
                          subject = "Record",
                          data = imp_data,
                          ng = 5),
                  minit = mm1, rep = 20, maxiter = 20)

summary_table <- data.frame(summarytable(mm1, mm2, mm3, mm4, mm5, which = c('G', "AIC", "BIC", "entropy", "%class")))

write.csv(summary_table, "results\\models\\03_trajectory\\trajectory_summary_table.csv")

upd_mm2 <- update(mm2)
mbrain2_u <- upd_mm2[[1]]
mliver2_u <- upd_mm2[[2]]
mefw2_u <- upd_mm2[[3]]

upd_mm3 <- update(mm3)
mbrain3_u <- upd_mm3[[1]]
mliver3_u <- upd_mm3[[2]]
mefw3_u <- upd_mm3[[3]]

upd_mm4 <- update(mm4)
mbrain4_u <- upd_mm4[[1]]
mliver4_u <- upd_mm4[[2]]
mefw4_u <- upd_mm4[[3]]

upd_mm5 <- update(mm5)
mbrain5_u <- upd_mm5[[1]]
mliver5_u <- upd_mm5[[2]]
mefw5_u <- upd_mm5[[3]]

saveRDS(mm2, "results\\models\\03_trajectory\\fits\\trajectory_2class_multivariate.rds")
saveRDS(mbrain2_u, "results\\models\\03_trajectory\\fits\\trajectory_2class_brain.rds")
saveRDS(mliver2_u, "results\\models\\03_trajectory\\fits\\trajectory_2class_liver.rds")
saveRDS(mefw2_u, "results\\models\\03_trajectory\\fits\\trajectory_2class_efw.rds")

saveRDS(mm3, "results\\models\\03_trajectory\\fits\\trajectory_3class_multivariate.rds")
saveRDS(mbrain3_u, "results\\models\\03_trajectory\\fits\\trajectory_3class_brain.rds")
saveRDS(mliver3_u, "results\\models\\03_trajectory\\fits\\trajectory_3class_liver.rds")
saveRDS(mefw3_u, "results\\models\\03_trajectory\\fits\\trajectory_3class_efw.rds")

saveRDS(mm4, "results\\models\\03_trajectory\\fits\\trajectory_4class_multivariate.rds")
saveRDS(mbrain4_u, "results\\models\\03_trajectory\\fits\\trajectory_4class_brain.rds")
saveRDS(mliver4_u, "results\\models\\03_trajectory\\fits\\trajectory_4class_liver.rds")
saveRDS(mefw4_u, "results\\models\\03_trajectory\\fits\\trajectory_4class_efw.rds")

saveRDS(mm5, "results\\models\\03_trajectory\\fits\\trajectory_5class_multivariate.rds")
saveRDS(mbrain5_u, "results\\models\\03_trajectory\\fits\\trajectory_5class_brain.rds")
saveRDS(mliver5_u, "results\\models\\03_trajectory\\fits\\trajectory_5class_liver.rds")
saveRDS(mefw5_u, "results\\models\\03_trajectory\\fits\\trajectory_5class_efw.rds")
