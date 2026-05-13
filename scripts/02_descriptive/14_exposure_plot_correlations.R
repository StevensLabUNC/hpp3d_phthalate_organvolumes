library(tidyverse)
library(reshape2)
library(gtsummary)
library(gt)

source("scripts\\99_utils\\config.R")

data <- read.csv("derived_data\\cleaned_dataset.csv") %>%
  group_by(Record) %>% 
  slice(1) %>% 
  filter(a_sample == 1)

# Pregnancy Average Concentrations
exps <- data[, preg_exposures]

cor_mat <- cor(exps, method = "spearman", use = "pairwise.complete.obs")

cor_long <- melt(cor_mat)
cor_long$Var1 <- factor(cor_long$Var1, levels = preg_exposures)
cor_long$Var2 <- factor(cor_long$Var2, levels = preg_exposures)

cor_long$Var1_num <- as.numeric(cor_long$Var1)
cor_long$Var2_num <- as.numeric(cor_long$Var2)

lower <- subset(cor_long, Var1_num < Var2_num)
upper <- subset(cor_long, Var1_num > Var2_num)

heatmap <- ggplot() +
  geom_tile(data = lower,
            aes(x = Var1, y = Var2, fill = value),
            color = "white", linewidth = 0.3) +
  geom_text(data = upper,
            aes(x = Var1, y = Var2, label = sprintf("%.2f", value)),
            size = 3) +
  geom_text(data = subset(cor_long, Var1_num == Var2_num),
            aes(x = Var1, y = Var2, label = "—"),
            color = "grey50") +
  scale_fill_gradient2(
    low = "#3B4CC0", mid = "white", high = "#B40426",
    midpoint = 0, limits = c(-1, 1),
    name = element_blank()) +
  coord_fixed() +
  scale_x_discrete(labels = preg_explabels) +
  scale_y_discrete(limits = rev(preg_exposures), labels = preg_explabels) +
  theme_minimal(base_size = 12) +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1, vjust = 1),
    panel.grid = element_blank(),
    axis.title = element_blank()) +
  labs(title = "Pregnancy-Average Concentrations")

ggsave("results\\figures\\02_exposure\\exposure_corr_pregnancy_average.png", heatmap, width = 6, height = 5, dpi = 300)


# Trimester 1 Concentrations
t1_exps <- data[, t1_exposures]

cor_mat <- cor(t1_exps, method = "spearman", use = "pairwise.complete.obs")

cor_long <- melt(cor_mat)
cor_long$Var1 <- factor(cor_long$Var1, levels = t1_exposures)
cor_long$Var2 <- factor(cor_long$Var2, levels = t1_exposures)

cor_long$Var1_num <- as.numeric(cor_long$Var1)
cor_long$Var2_num <- as.numeric(cor_long$Var2)

lower <- subset(cor_long, Var1_num < Var2_num)
upper <- subset(cor_long, Var1_num > Var2_num)

t1_heatmap <- ggplot() +
  geom_tile(data = lower,
            aes(x = Var1, y = Var2, fill = value),
            color = "white", linewidth = 0.3) +
  geom_text(data = upper,
            aes(x = Var1, y = Var2, label = sprintf("%.2f", value)),
            size = 3) +
  geom_text(data = subset(cor_long, Var1_num == Var2_num),
            aes(x = Var1, y = Var2, label = "—"),
            color = "grey50") +
  scale_fill_gradient2(
    low = "#3B4CC0", mid = "white", high = "#B40426",
    midpoint = 0, limits = c(-1, 1),
    name = element_blank()) +
  coord_fixed() +
  scale_x_discrete(labels = t1_explabels) +
  scale_y_discrete(limits = rev(t1_exposures), labels = t1_explabels) +
  theme_minimal(base_size = 12) +
  theme(
    axis.text.x = element_text(angle = 45, hjust = 1, vjust = 1),
    panel.grid = element_blank(),
    axis.title = element_blank()) +
  labs(title = "Early Pregnancy Concentrations")

ggsave("results\\figures\\02_exposure\\exposure_corr_early_pregnancy.png", t1_heatmap, width = 6, height = 5, dpi = 300)

