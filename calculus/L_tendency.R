# This script calculates the L-theil every 5 years for the data provided by the UN and the WIID
# and stores the same measure as calculated by Milanovic using his data.

## 0. SET UP
# Set up the common enviornment and load the functionality in /R folder.
source("00_setup.R") 

# Set up common variables.
from_year <- as.numeric(1990)
to_year <- as.numeric(2023)
year_dif <- as.numeric(5)
focus_index <- "L_theil"
target_years <- c(seq(from = 1990, to = 2023, by = 5), 2023)

## 1. LOAD AND PREPARE DATA

population_data <- get_population_data(data_file_path = "input_data/WPP2024_GEN_F01_DEMOGRAPHIC_INDICATORS_FULL.xlsx", trg_years = c(trg_year))

income_data <- get_income_data( data_file_path = "input_data/wiidglobal_6.xlsx", filters = list(year = c(trg_year)))

# Join the population and income (and inequalities within-country) databases. And add the global data for each year (total population, inequality and gdp.)

population_gdp <- inner_join(population_data, income_data, by = c("c3" , "year") ) |> add_global_data(population_gdp, year)

## 2. CALCULATE L-THEIL

# Run calcular_desigualtat_data_by_vars (calculates the MLD index) for each target year.

inequality <- lapply(target_years, function(yr) {
  calcular_desigualtat_data_by_vars(
    data[["gdp"]] |> filter(year == yr),
    data[[ge_theta]] |> filter(year == yr),
    data[["popu"]] |> filter(year == yr),
    tipus = focus_index
  )
})

# Store in a data frame that also captures the year evaluated and the data sources (only WIID and UN for now)

inequality <- data.frame(
  YEAR = target_years,
  L_theil = unlist(list$total),
  Type = rep("WIID", length(target_years)),
  stringsAsFactors = FALSE
)

inequality[[focus_index]] <- as.numeric(uneq[[focus_index]])
inequality$YEAR <- as.numeric(inequality$YEAR)

# Store in a data frame the MLD as Milanovic evaluated using different data.

mlvc <- data.frame(
  YEAR = c(2008, 2013, 2013, 2018),
  L_theil = c( 0.82, 0.74, 0.70, 0.65),
  Type =c("mlcv1", "mlcv1", "mlcv2", "mlcv2"),
  stringsAsFactors = FALSE
)

mlvc_wiid <- inequality |> bind_rows(mlvc)

## 3. STORE THE RESULTS

save_to_excel(data = inequality, sheet = "tendency_WIID_data" , excel_path = paste0("resultats/%s_tendency.xlsx", focus_index), overwritte = TRUE)
save_to_excel(data = mlvc_wiid, sheet = "tendency_WIID_mlvc_data" , excel_path = paste0("resultats/%s_tendency.xlsx", focus_index), overwritte = TRUE)
