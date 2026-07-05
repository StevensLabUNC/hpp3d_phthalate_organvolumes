library(ggplot2)
library(patchwork)

curves4 <- readRDS("results//figures//06_trajectory//trajectory_4class_curves.rds")
forest4 <- readRDS("results//figures//06_trajectory//forest_probabilistic_class_odds_adj.rds")

comb4 <- wrap_elements(curves4) / forest4 +
  plot_annotation(tag_levels = "a") +
  plot_layout(heights = c(2.5, 1.5))

ggsave("results\\figures\\06_trajectory\\curves_forest_4group.png", comb4, width = 14, height = 8, dpi = 500)

curves3 <- readRDS("results//figures//06_trajectory//trajectory_3class_curves.rds")
forest3 <- readRDS("results//figures//06_trajectory//forest_probabilistic_3class_odds_adj.rds")

comb3 <- wrap_elements(curves3) / forest3 +
  plot_annotation(tag_levels = "a") +
  plot_layout(heights = c(2.5, 1.5))

ggsave("results\\figures\\06_trajectory\\curves_forest_3group.png", comb3, width = 14, height = 8, dpi = 500)
