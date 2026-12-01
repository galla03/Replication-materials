library(scales)
library(Cairo)
source("00_setup.R")

flows_estimates <-  c("sd_drop_neg", "sd_rev_neg", "mig_rate", "da_min_open", "da_min_closed", "da_pb_closed") # "mig_prev" 
clean_flows <- c(
    "Stock differencing (drop negative)",
    "Stock differencing (reverse negative)",
    "Migration rates",
    "Demogr. act. (open minimisation)",
    "Demogr. act. (closed minimisation)",
    "Demogr. act. (closed pseudo-Bayesian)"
)

all_dif <- read_xlsx("results/counterfactuals_data.xlsx", sheet = "all_differences")
methods_all_dif <- all_dif |> filter(mig_estimate_type %in% flows_estimates) 
abel_data_all_dif <- all_dif |> filter(mig_estimate_type == "mig_prev")

abel_data_1990_2020 <- all_dif |> filter(year %in% seq(from = 1990, to = 2015, by = 5))
abel_data_2020_2022 <- all_dif |> filter(year == 2020)

sum_data <- read_xlsx("results/counterfactuals_data.xlsx", sheet = "total_differences")
methods_sum_data <- sum_data |> filter(mig_estimate_type %in% flows_estimates) 
abel_data_sum_data <- sum_data |> filter(mig_estimate_type == "mig_prev") 

theme_counterfactuals <- function() {
  theme <- theme_minimal() + theme(
    legend.position = "bottom",
    legend.title = element_text(size = 11),
    legend.text = element_text(size = 11),
    strip.text = element_text(hjust = 0, face = "bold"),
    panel.background = element_blank(),
    plot.background = element_blank(),
    panel.grid =element_blank(),
    axis.text.x = element_text(hjust = 1),
    panel.spacing=unit(2,"lines")
  )

  return(theme)
}
  
plot_multi_counterfactuals <- function(data, total_delta = NULL, fill_name = "Variable contribution", facet_wrap_var = "mig_estimate_type", clean_levels = NULL) {
    wdt <- 0.45
    col_position <- "stack"

    plt <- ggplot( data, aes(x = Years, y = Delta, fill = Contribution_group) ) +
        geom_col(width = wdt, position = col_position)

    facet_vals <- if (is.factor(data[[facet_wrap_var]])) {
      levels(droplevels(data[[facet_wrap_var]]))
    } else {
      sort(unique(data[[facet_wrap_var]]))
    }

    if (!is.null(clean_levels)) {
      facet_labels <- clean_levels[seq_along(facet_vals)]
    } else {
      facet_labels <- paste0(letters[seq_along(facet_vals)], ".")
    }
    facet_titles <- setNames(facet_labels, facet_vals)

    plt <- plt +
        facet_wrap( vars(!!sym(facet_wrap_var)), ncol = 3, labeller = as_labeller(facet_titles)) +
        scale_x_discrete() +
        theme_counterfactuals() +
        geom_hline( yintercept = 0, color = "grey50", linewidth = 0.5 ) +
        labs(x = "Years", y = "Contribution") +
        scale_fill_manual(
          name = NULL,
          values = c( "Delta_BL" = "#dd5037", "Delta_WL" = "#0075a3", "Delta_ML" = "#349c39", "Delta_NL" = "#ffb62f"),
          labels = c( "Delta_BL" = expression(Delta[B]*L), "Delta_WL" = expression(Delta[W]*L), "Delta_ML" = expression(Delta[M]*L), "Delta_NL" = expression(Delta[N]*L))
        )

    if(!is.null(total_delta)){
      plt <- plt + geom_point(data = total_delta, aes(x = Years, y = Total_Delta, alpha = "Added"), inherit.aes = FALSE, size = 2, color = "grey20") +
        scale_alpha_manual( name = NULL, values = c("Added" = 1), labels = expression(Delta * L), guide = guide_legend(
             override.aes = list( fill = "grey20", alpha = 1, size = 2 ) ) )
    }
    return(plt)
}

plot_single_counterfactuals <- function(data, total_delta = NULL, sub_data = NULL, fill_name = "Variable contribution") {
    wdt <- 0.45
    subdata_wdt <- 0.18
    col_position <- "stack"

    plt <- ggplot( data, aes(x = Years, y = Delta, fill = Contribution_group) ) +
        geom_col(width = wdt, position = col_position)

    if (!is.null(sub_data)) {
      plt <- plt + 
        geom_col( data = sub_data, aes(x = Years, y = Delta, fill = Contribution_group),
          inherit.aes = FALSE, width = subdata_wdt, position = col_position)
    }

    plt <- plt +
        scale_x_discrete() +
        theme_counterfactuals() +
        geom_hline( yintercept = 0, color = "grey50", linewidth = 0.5 ) +
        labs(x = "Years", y = "Contribution") +
        scale_fill_manual(
          name = NULL,
          values = c( "Delta_BL" = "#dd5037", "Delta_WL" = "#0075a3", "Delta_ML" = "#349c39", "Delta_NL" = "#ffb62f"),
          labels = c( "Delta_BL" = expression(Delta[B]*L), "Delta_WL" = expression(Delta[W]*L), "Delta_ML" = expression(Delta[M]*L), "Delta_NL" = expression(Delta[N]*L))
        )

    if(!is.null(total_delta)){
      plt <- plt + geom_point(data = total_delta, aes(x = Years, y = Total_Delta, alpha = "Added"), inherit.aes = FALSE, size = 2, color = "grey20") +
        scale_alpha_manual( name = NULL, values = c("Added" = 1), labels = expression(Delta * L), guide = guide_legend(
             override.aes = list( fill = "grey20", alpha = 1, size = 2 ) ) )
    }
    return(plt)
}

plot_stack_sum <- plot_multi_counterfactuals(
    data = methods_all_dif,
    total_delta = methods_sum_data,
    facet_wrap_var = "mig_estimate_type",
    clean_levels = NULL # Change to "clean_flows" to display titles on top of each figure.
)

plot_stack_sum <- plot_single_counterfactuals(
    data = abel_data_1990_2020,
    sub_data = abel_data_2020_2022,
    total_delta = sum_data
)

ggsave("results/plots/counterfactuals_abel_data.pdf", plot = plot_stack_sum, device = cairo_pdf, width = 15, height = 14, units = "cm") 
ggsave("results/plots/methods_counterfactuals.pdf", plot = plot_stack_sum, device = cairo_pdf, width = 21, height = 14, units = "cm", create.dir = TRUE)
