library(ggh4x)
source("00_setup.R")

wiid_data <- read_xlsx(paste0("resultats/%s_tendency.xlsx", focus_index), sheet = "tendency_WIID_data")
widd_mlvc_data <- read_xlsx(paste0("resultats/%s_tendency.xlsx", focus_index), sheet = "tendency_WIID_mlvc_data")

plot <- ggplot(wiid_data, aes(x = YEAR, y = L_theil, color = Type)) +
  geom_line(linewidth = 1) +
  geom_point(size = 3) +
  ylim(0.5, 1.25)+
  theme_minimal() +
  geom_segment( aes(x = 1990, xend = 2023, y = 0.5, yend = 0.5), color = "black", linewidth = 0.4 ) +
  geom_segment( aes(x = 1990, xend = 1990, y = 0.5, yend = Inf), color = "black", linewidth = 0.4) +
  scale_color_manual(name = NULL, values = c("#dd5037"))+
  scale_x_continuous(breaks = c(seq(from = 1990, to = 2020, by = 5), 2022)) +
  scale_y_continuous(breaks = seq(from = 0.5, to = 1.2, by = 0.1)) +
  theme(
    legend.position = "none",
    panel.grid = element_blank(),
    axis.ticks = element_line(color = "black", linewidth = 0.5),
    axis.ticks.length = unit(8, "pt"),
    axis.text = element_text(size = 10),
    axis.title.x = element_text(margin = margin(t = 15)),
    axis.title.y = element_text(margin = margin(r = 15))
  ) +
  labs(x = "Year", y = "Mean Log Deviation")+
  coord_axes_inside( xintercept = 1990, yintercept = 0.5, labels_inside = TRUE, clip = "off" )

ggsave(paste0("Ltdcy_WIID.pdf"), plot = plot, device = cairo_pdf, width = 16, height = 14, units = "cm")

plot <- ggplot(widd_mlvc_data, aes(x = YEAR, y = L_theil, color = Type, shape = Type)) +
  geom_line(linewidth = 1) +
  geom_point(size = 3) +
  ylim(0.5, 1.25)+
  theme_minimal() +
  geom_segment( aes(x = 1990, xend = 2023, y = 0.5, yend = 0.5), color = "black", linewidth = 0.4 ) +
  geom_segment( aes(x = 1990, xend = 1990, y = 0.5, yend = Inf), color = "black", linewidth = 0.4 ) +
  scale_color_manual(
    name = "Data Source",
    values = c("#dd5037", "#349c39", "#ffb62f"),
    labels = c("WIID", "Milanovic (2022)", "Milanovic (2022)")
  ) + 
  scale_shape_manual(
    name = "Data Source",
    values = c(16, 17, 15),
    labels = c("WIID", "Milanovic (2022)", "Milanovic (2022)")
  ) + 
  scale_x_continuous(breaks = c(seq(from = 1990, to = 2020, by = 5), 2022)) +
  scale_y_continuous(breaks = seq(from = 0.5, to = 1.2, by = 0.1)) +
  theme(
    legend.position = "bottom",
    panel.grid = element_blank(),
    axis.ticks = element_line(color = "black", linewidth = 0.5),
    axis.ticks.length = unit(8, "pt"),
    axis.title.x = element_text(margin = margin(t = 15)),
    axis.title.y = element_text(margin = margin(r = 15))
  ) +
  labs(x = "Year", y = "Mean Log Deviation")+
  coord_axes_inside( xintercept = 1990, yintercept = 0.5, labels_inside = TRUE, clip = "off" )

ggsave(paste0("Ltdcy_WIID_mlvc.pdf"), plot = plot, device = cairo_pdf, width = 16, height = 14, units = "cm")