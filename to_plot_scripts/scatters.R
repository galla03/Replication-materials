library(dplyr)
library(fs)
library(openxlsx)
library(tidyr)
library(ggh4x)
source("00_setup.R")

aprox_data_migration <- read_xlsx("counterfactuals/resultats/migration_contribution_analysis/counterfactuals_data.xlsx", sheet = "all_diferences")
6_methods_sum_data <- read_xlsx("counterfactuals/resultats/migration_contribution_analysis/counterfactuals_data.xlsx", sheet = "added_differences")


plot1 <- ggplot(scatter_data, aes(x=Migration, y=mig_aprox, group = 1)) + 
  geom_point( color="#69b3a2", size = 3) +
  geom_smooth(method=lm , color=alpha("black", 0.85), se=FALSE, linewidth = 0.85) +
  geom_hline(yintercept = 0, color = alpha("black", 0.7), linewidth = 0.6) +
  geom_vline(xintercept = 0, color = alpha("black", 0.7), linewidth = 0.6) +
  theme_minimal() + 
  scale_y_continuous(labels = label_number(accuracy = 0.001), breaks = c(0.025, 0.050, 0.075)) +
  scale_x_continuous(labels = label_number(accuracy = 0.001), breaks = c(0.025, 0.050, 0.075)) +
  theme(
    axis.title = element_text(size = 12),
    axis.text = element_text(size = 10),
    panel.grid = element_blank(),
    axis.ticks = element_line(color = "black", linewidth = 0.4),
    axis.ticks.length = unit(8, "pt"),
  ) +
  coord_axes_inside(
    xintercept = 0,
    yintercept = 0,
    labels_inside = "x"
  )+
  labs(x = expression(Delta[M]*L), y = expression(widehat(Delta[M]*L)))

ggsave(paste0("migration_L_approx.pdf"), plot = plot1, device = cairo_pdf, width = 15, height = 14, units = "cm")

plot2 <- ggplot(scatter_data, aes(x=Natality, y=nat_aprox, group = 1)) + 
  geom_point( color="#69b3a2", size = 3) +
  geom_smooth(method=lm , color=alpha("black", 0.85), se=FALSE, linewidth = 0.85) +
  geom_hline(yintercept = 0, color = alpha("black", 0.7), linewidth = 0.6) +
  geom_vline(xintercept = 0, color = alpha("black", 0.7), linewidth = 0.6) +
  theme_minimal() +
  scale_y_continuous(labels = label_number(accuracy = 0.1), breaks = c(0.1, 0.2, 0.3)) +
  scale_x_continuous(labels = label_number(accuracy = 0.1), breaks = c(0.1, 0.2, 0.3)) +
  theme(
    axis.title = element_text(size = 12),
    axis.text = element_text(size = 10),
    panel.grid = element_blank(),
    axis.ticks = element_line(color = "black", linewidth = 0.4),
    axis.ticks.length = unit(8, "pt"),
  ) +
  coord_axes_inside(
    xintercept = 0,
    yintercept = 0,
    labels_inside = TRUE
  ) +
  labs(x = expression(Delta[N]*L), y = expression(widehat(Delta[N]*L)))

ggsave(paste0("natality_L_approx.pdf"), plot = plot2, device = cairo_pdf, width = 15, height = 14, units = "cm")
