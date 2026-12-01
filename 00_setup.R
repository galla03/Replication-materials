# Preparar les dades d'entrada
input_folder <- "input_data"

datasets <- list(
  WPP = list(
    url = paste0(
      "https://population.un.org/wpp/assets/Excel%20Files/",
      "1_Indicator%20(Standard)/EXCEL_FILES/1_General/",
      "WPP2024_GEN_F01_DEMOGRAPHIC_INDICATORS_FULL.xlsx"
    ),
    file = "input_data/WPP2024_GEN_F01_DEMOGRAPHIC_INDICATORS_FULL.xlsx"
  ),

  Migration_latest = list(
    url = paste0(
      "https://data.humdata.org/dataset/e09595bd-f4c5-4a66-8130-5a05f14d5e64/",
      "resource/67b2d6fc-ff4f-4d04-a75e-80e3de81b072/",
      "download/international_migration_flow.csv"
    ),
    file = "input_data/international_migration_flow.csv"
  ) , 

  Migration_6method = list(
    url = paste0(
      "https://ndownloader.figshare.com/files/53235671"
    ),
    file = "input_data/bilat_mig.csv"
  )

)

for (dataset in datasets) {
  if (!file.exists(dataset$file)) {
    message("Downloading: ", dataset$file)
    download.file( url = dataset$url, destfile = dataset$file, mode = "wb", method = "libcurl" )
  } else {
    message("File is already downloaded: ", dataset$file)
  }
}

if (!file.exists("input_data/bilat_mig.csv")){
  message("Please go to: https://www.wider.unu.edu/database/world-income-inequality-database-wiid#WIIDcomp and download wiidglobal.xlsx (36.36 MB)")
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