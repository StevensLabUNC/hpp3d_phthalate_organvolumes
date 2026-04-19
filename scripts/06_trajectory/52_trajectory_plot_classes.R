library(lcmm)

brain3 <- readRDS("results\\models\\03_trajectory\\fits\\trajectory_3class_brain.rds")
liver3 <- readRDS("results\\models\\03_trajectory\\fits\\trajectory_3class_liver.rds")
efw3 <- readRDS("results\\models\\03_trajectory\\fits\\trajectory_3class_efw.rds")

pred <- data.frame(ga_us = seq(91, 259, by = 7))
pred$ga_sq <- pred$ga_us^2

pred_brain3 <- predictY(brain3, newdata = pred)
pred_liver3 <- predictY(liver3, newdata = pred)
pred_efw3 <- predictY(efw3, newdata = pred)

png("results\\figures\\06_trajectory\\trajectory_3class_curves.png", width = 3000, height = 1500, res = 300)

par(mfrow = c(1, 3))
plot(pred_brain3, lwd = 2,
     main = "Predicted trajectories for log brain volume",
     xlab = "Gestational age (days)", ylab = "Log brain volume", 
     legend.loc = "bottomright")
plot(pred_liver3, lwd = 2,
     main = "Predicted trajectories for log liver volume",
     xlab = "Gestational age (days)", ylab = "Log liver volume", 
     legend = NULL)
plot(pred_efw3, lwd = 2,
     main = "Predicted trajectories for log EFW",
     xlab = "Gestational age (days)", ylab = "Log EFW", 
     legend = NULL)
dev.off()


brain4 <- readRDS("results\\models\\03_trajectory\\fits\\trajectory_4class_brain.rds")
liver4 <- readRDS("results\\models\\03_trajectory\\fits\\trajectory_4class_liver.rds")
efw4 <- readRDS("results\\models\\03_trajectory\\fits\\trajectory_4class_efw.rds")

pred_brain4 <- predictY(brain4, newdata = pred)
pred_liver4 <- predictY(liver4, newdata = pred)
pred_efw4 <- predictY(efw4, newdata = pred)

png("results\\figures\\06_trajectory\\trajectory_4class_curves.png", width = 3000, height = 1500, res = 300)

par(mfrow = c(1, 3))
plot(pred_brain4, lwd = 2,
     main = "Predicted trajectories for log brain volume",
     xlab = "Gestational age (days)", ylab = "Log brain volume", 
     legend.loc = "bottomright")
plot(pred_liver4, lwd = 2,
     main = "Predicted trajectories for log liver volume",
     xlab = "Gestational age (days)", ylab = "Log liver volume", 
     legend = NULL)
plot(pred_efw4, lwd = 2,
     main = "Predicted trajectories for log EFW",
     xlab = "Gestational age (days)", ylab = "Log EFW", 
     legend = NULL)
dev.off()