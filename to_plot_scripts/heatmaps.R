### CARGAR LIBRERÍAS

library(tidyverse)
library(readxl)
library(scales)
library(palettes)
library(Cairo)
library(patchwork)
library(ggh4x)

trg_year <- 1990
theta_index <- 0
ge_theta <- paste0("ge", theta_index)

### DEFINICIÓN DE TEMA

# Los gráficos están diseñados para caber dos en una hoja A4
# Los elementos gráficos están adaptados para ese tamaño
# En caso de necesitar modificar el tamaño, será necesario adaptar elementos tipográficos, márgenes, etc.

theme_heatmaps <- function(tamano_base = 12, y_text_size = 0.35) {
    theme_minimal(base_size = tamano_base) +
    theme(plot.title = element_text(size = rel(1), face = "bold", margin = margin(t = 2, b = 0, unit = "mm")),
          plot.margin = margin(r = 15, unit = "mm"),
          plot.caption = element_text(size = rel(0.75)), margin = margin(t = 0, b = 0, unit = "mm"),
          axis.title.y.left = element_text(size = rel(1), margin = margin(l = 0, r = 2, b = 0, unit = "mm")),
          axis.title.x.top = element_text(size = rel(1), margin = margin(t = 0, b = 2, unit = "mm")),
          legend.position = "bottom",
          legend.location = "plot",
          legend.margin =  margin(b = 0, t = -2, unit = "mm"),
          legend.title = element_blank(),
          legend.key = element_rect(color = "#bbbbbb", linewidth = 0.25),
          legend.text = element_text(size = rel(0.4)),
          legend.text.position = "bottom",
          legend.key.height = unit(3, "mm"),
          legend.key.width = unit(c(rep(1, 5), 1, rep(1, 5)), "mm"),
          panel.grid = element_blank(),
          axis.text.x.top = ggtext::element_markdown(
                size = rel(0.35),
                margin = margin(b = 1, t = 0, unit = "mm"),
                angle = 90),
          axis.text.y = ggtext::element_markdown(
                size = rel(y_text_size),
                margin = margin(r = 0, l = 0, unit = "mm")))
}

theme_scatter <- function(tamano_base = 12, y_text_size = 0.35) {
    theme_minimal(base_size = tamano_base) +
    theme(plot.title = element_text(size = rel(1), face = "bold", margin = margin(t = 2, b = 0, unit = "mm")),
          plot.margin = margin(r = 15, unit = "mm"),
          plot.caption = element_text(size = rel(0.75)), margin = margin(t = 0, b = 0, unit = "mm"),
          axis.title.y.left = element_text(size = rel(1), margin = margin(l = 0, r = 2, b = 0, unit = "mm")),
          panel.grid = element_blank(),
          axis.text.y = ggtext::element_markdown(
                size = rel(y_text_size),
                margin = margin(r = 0, l = 0, unit = "mm")),
          axis.ticks = element_line(color = "black", linewidth = 0.4),
          axis.ticks.length = unit(8, "pt"),
          axis.line = element_blank(),
          axis.text.x = element_blank()
        )
}

### CARGAR DATOS 

# Cargar pestaña "Países"
nodos <- readxl::read_xlsx("b_if_data.xlsx", sheet = paste0("Popu_gdp_if_", trg_year)) |> 
        # Ordenar la columna de paises (como factor) por GDP
        mutate(paises_ordenados = fct_reorder(as.factor(c3), gdp))

# Obtener la lista de paises de interés
paises_de_interes <- unique(nodos$c3)

# Obtener el orden de los países de interés
orden_paises <- levels(nodos$paises_ordenados)

# Cargar pestaña "Indicadores"
enlaces <- readxl::read_xlsx("b_if_data.xlsx", sheet = paste0("bif_", trg_year)) |>
    # filtrar tabla indicadores por países que existen en la pestaña de países
    filter(x %in% paises_de_interes & y %in% paises_de_interes) |> 
    # ordenar los factores de las columnas de origen (y) y destino (x) para ggplot
    mutate(orig = fct_relevel(as.factor(x), orden_paises),
           dest = fct_relevel(as.factor(y), rev(orden_paises))) |> 
    arrange(y)

crear_scatter <- function(dataset = nodos){

    plot <- ggplot(dataset, aes(x = gdp, y = .data[[paste0("if_", ge_theta)]])) +
        geom_point(color = "#944031", size = 3) +
        geom_hline(yintercept = 0, color = "black", linewidth = 0.6) +
        geom_vline(xintercept = 0, color = "black", linewidth = 0.6) + 
        annotate( "label", x = x_breaks, y = 0, label = scales::label_dollar()(x_breaks), vjust = 1.7, hjust = 0.5, fill = "transparent", size = 3.2,linewidth = 0) +
        annotate( "label", x = x_breaks, y = 0, label = rep("|", length(x_breaks)), vjust = 0.75, hjust = 0.5, fill = "transparent", size = 3.2,linewidth = 0) +
        scale_x_continuous(breaks = x_breaks) +
        theme_scatter(y_text_size = 1) +
        labs( title = "a.", x = "GDPpc", y = expression("Influence function: " * {varphi[j]}^L) ) +
        coord_axes_inside( xintercept = 0, yintercept = 0, labels_inside = "x", clip = "off" )

    return(plot)
}

## FUNCIÓN PARA CREAR LOS GRÁFICOS

crear_heatmap <-function(dataset = enlaces, 
                    variable, # para poder automatizar la creación de un heatmap por cada indicador de interés
                    around_zero = 0.005, # para crear la clase central 
                    umbral = 0.0005){

  # valores para elementos gráficos
    colores <- c("#004c6d", "#3d708f", "#6996b3", "#94bed9", "#c1e7ff", "transparent", "#ffd7cc", "#dda394", "#ba7160", "#944031", "#6d0202")

    country_levels <- levels(nodos$paises_ordenados)
    n_countries <- length(country_levels)

    # Algunes comprovacions dels païssos i gdp.
    gdp_ref <- nodos |> distinct(c3, gdp) |> mutate(c3 = as.character(c3)) |> filter(is.finite(gdp), gdp > 0)

    gdp_by_country <- gdp_ref$gdp[match(country_levels, gdp_ref$c3)]

    # Dividir el païssos en 4 grups iguals.
    # ceiling() ja otorga una etiqueta 1,2,3,4 a cada país, però usem pmin per si hi ha algun error de presició als darrers valors.
    segment_by_country <- pmin( 4L, ceiling(seq_len(n_countries) * 4 / n_countries) ) 

    # Boundaries between the four groups. 
    # diff() calcula les difernecies entre cada etiqeuta i la seva consecutiva, i which() es queda amb la diferent de 0
    boundary_idx <- which(diff(segment_by_country) != 0)
    print(boundary_idx)
    # Country centres for the flow labels
    segment_centres <- vapply(1:4, function(k) { mean(which(segment_by_country == k)) }, numeric(1))

    flow_labels <- expand.grid(orig = 1:4, dest = 1:4) |>
        mutate(
            x = country_levels[pmax(
                1, pmin(n_countries, round(segment_centres[orig]))
            )],
            y = country_levels[pmax(
                1, pmin(n_countries, round(segment_centres[dest]))
            )],
            label = c(
                "L → L", "LM → L", "UM → L", "H → L",
                "L → LM", "LM → LM", "UM → LM", "H → LM",
                "L → UM", "LM → UM", "UM → UM", "H → UM",
                "L → H", "LM → H", "UM → H", "H → H"
            )
        ) |>
        filter(!is.na(x), !is.na(y))

    # GDP values at the three boundaries
    # Calculem la mitjana geomètrica, ja que estem treballant amb els log-GDPs, per a posar la línia entre els nodes de la frontera. 
    gdp_cuts <- sqrt( gdp_by_country[boundary_idx] * gdp_by_country[boundary_idx + 1] )

    context_gdp <- country_levels[boundary_idx+4]
    labels_gdp <- scales::dollar(gdp_cuts, accuracy = 1)
    print(context_gdp)

  # recoger la variable que se ha pasado como argumento textual de la función
    variable_sym <- rlang::sym(variable)

  #  detectar B al final del nombre de la variable para crear el título correspondiente
    if (stringr::str_detect(variable, "B$")) {
        titulo <- "Panel A"
    } else {
        titulo <- "Panel B"
    }

  # 
    dataset[[variable]] <- dataset[[variable]] * 1000000000

    # clasificar la variable de interés para colorearla
    # cinco clases para valores negativos, cinco clases para valores positivos, una clase central 0+-umbral
    dataset <- dataset |> 
      # separar los valores de la variable de interés en tres columnas (inferior, clase central, superior)
        mutate(inf = case_when(
                    !!variable_sym < 0 - umbral ~ !!variable_sym,
                    .default = NA
              ),
              inter = case_when(
                    !!variable_sym >= 0 - umbral & !!variable_sym < 0 + umbral ~ !!variable_sym,
                    .default = NA
              ),
              sup = case_when(
                    !!variable_sym >= 0 + umbral ~ !!variable_sym,
                    .default = NA
              ),
        # clasificar cada una de la nuevas variables (la intermedia en una única clase, las otras en 5 clases cada una)
              clases_inf = cut_number(inf, 5),
              clases_inter = cut_number(inter, 1),
              clases_sup = cut_number(sup, 5),
        # crear variable "color" y ordenar el factor para que se pinte correctamente
              color = paste0(as.character(clases_inf), as.character(clases_inter), as.character(clases_sup)),
              color = str_remove_all(color, "NA"),
              color = as.factor(color),
              color = fct_relevel(color, levels(clases_inf), levels(clases_inter), levels(clases_sup))
        )
  
    # crear el gráfico
    plot <- ggplot(dataset, aes(x = orig,
                                y = fct_rev(dest), 
                                fill = color)) +
        geom_tile(color = "transparent") +
        coord_equal() +
        # labs(title = paste0("Color coded variable: ", variable),
        labs( title = "b.",
            caption = paste0("Central class: ±", umbral),
            y = "Destination country",
            x = "Country of Origin") +
        # elementos de referencia
        geom_vline( xintercept = boundary_idx + 0.5, linetype = "solid", linewidth = 0.1) +
        geom_hline( yintercept = n_countries - boundary_idx + 0.5, linetype = "solid", linewidth = 0.1) +
        ## etiquetas de los tres puntos de corte del PIB, (calculadas dinámicamente)
        # annotate(geom = "text", y = country_levels[length(country_levels)], x = context_gdp, label = labels_gdp, color = "black", fontface = "bold", size = 1.75, hjust = 0) +
        annotate(geom = "text", y = context_gdp, x = country_levels[2], label = labels_gdp, color = "black", fontface = "bold", size = 1.75, hjust = 0) +
        # etiquetas tipo de flujo, centradas en cada combinación de segmentos
        annotate(geom = "label", x = flow_labels$x, y = flow_labels$y, label = flow_labels$label, size = 2) +
        scale_x_discrete(position = "top", guide = guide_axis(n.dodge = 3)) +
        scale_y_discrete(guide = guide_axis(n.dodge = 3)) +
        scale_fill_manual(values = colores, name = variable, drop = FALSE) +
        guides(fill = guide_legend(nrow = 1)) +
        theme_heatmaps() 
    
  # guardar el gráfico

    return(plot)
}

plot1 <- crear_scatter( x_breaks = c(25000, 50000, 75000, 100000, 125000) )
plot2 <- crear_heatmap( variable = paste0("bif_", ge_theta), umbral = 0.005 )

plot3 <- plot1 + plot2 + plot_layout( widths = c(1,1.5))
ggsave(paste0("b_if_",trg_year,".pdf"), plot = plot3, device = cairo_pdf, width = 30, height = 14, units = "cm")