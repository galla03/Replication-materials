# Preparar les dades d'entrada
input_folder <- "input_data"
zip_file <- "input_data.zip"

if (!dir.exists(input_folder)) {
  if (file.exists(zip_file)) {
    message("Descomprimint les dades d'entrada...")
    unzip(zip_file, exdir = ".")
    message("Dades descomprimides correctament.")
  } else {
    stop("No s'ha trobat ni la carpeta input_data ni el fitxer input_data.zip.")
  }
} else {
  message("La carpeta input_data ja existeix. No cal descomprimir.")
}

# 00_setup.R
library(purrr)

# 1. Carregar llibreries generals
pacman::p_load(dplyr, ggplot2, readxl, writexl, pracma, RcppAlgos, openxlsx, patchwork, ggtext)

# 2. Carregar automàticament totes les funcions dins la carpeta 'R/'
# list.files llista tots els fitxers que acaben en .R a la carpeta 'R'
scripts_a_carregar <- list.files(path = "R", pattern = "*.R", full.names = TRUE)

# walk executa source per a cada fitxer trobat
walk(scripts_a_carregar, source)

message("Tots els mòduls han estat carregats correctament.")