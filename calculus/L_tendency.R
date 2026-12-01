source("00_setup.R")
library(tidyr)
library(stringr)

#edit as desired
from_year <- as.numeric(1990)
to_year <- as.numeric(2023)
year_dif <- as.numeric(5)
focus_index <- "L_theil"
target_years <- seq(from = 1990, to = 2023, by = 1)

population_data <- get_population_data(data_file_path = "input_data/WPP2024_GEN_F01_DEMOGRAPHIC_INDICATORS_FULL.xlsx", trg_years = c(trg_year))

income_data <- get_income_data( data_file_path = "input_data/wiidglobal_6.xlsx", filters = list(year = c(trg_year)))

population_gdp_current <- inner_join(population_data, income_data, by = c("c3" , "year") ) |>
  select(country, c3, incomegroup, year, population, population_share, gdp, ge0, ge1, ge2) |>
  ungroup()

uneq = data.frame(
  YEAR = numeric(),
  L_theil = numeric(),
  Type = character(),
  stringsAsFactors = FALSE)

for (i in seq(from = 1990, to = 2023, by = 5)){
    data <- population_gdp_current |> filter(year == i) |> arrange(c3)
    year_tendency <- calcular_desigualtat_data_by_vars(data$gdp, data$ge0, data$population, tipus = focus_index)
    row <- c(i, year_tendency$total, "WIID")
    index <- nrow(uneq) + 1
    uneq[index, ] <- row
}

data <- population_gdp_current |> filter(year == 2023) |> arrange(c3)
tendency <- calcular_desigualtat_data_by_vars(data$gdp, data$ge0, data$population, tipus = focus_index)
row <- c(2023, tendency$total, "WIID")
index <- nrow(uneq) + 1
uneq[index, ] <- row

uneq[[focus_index]] <- as.numeric(uneq[[focus_index]])
uneq$YEAR <- as.numeric(uneq$YEAR)

mlvc <- data.frame(
  YEAR = c(2008, 2013, 2013, 2018),
  L_theil = c( 0.82, 0.74, 0.70, 0.65),
  Type =c("mlcv1", "mlcv1", "mlcv2", "mlcv2"),
  stringsAsFactors = FALSE
)

mlvc_wiid <- uneq |> bind_rows(mlvc)

save_to_excel(data = uneq, sheet = "tendency_WIID_data" , excel_path = paste0("resultats/%s_tendency.xlsx", focus_index), overwritte = TRUE)
save_to_excel(data = mlvc, sheet = "tendency_WIID_mlvc_data" , excel_path = paste0("resultats/%s_tendency.xlsx", focus_index), overwritte = TRUE)
