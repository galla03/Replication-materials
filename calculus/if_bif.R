source("00_setup.R")

target_years <- c(1990, 2000, 2010, 2015, 2023)

# Standard variables
possible_incomegroups <- c("Low income", "Lower middle income", "Upper middle income", "High income")

theta_index <- 0
ge_theta <- paste0("ge", theta_index)
x_ge_theta <- paste0("x_", ge_theta)
y_ge_theta <- paste0("y_", ge_theta)

population_data <- get_population_data( data_file_path = "input_data/WPP2024_GEN_F01_DEMOGRAPHIC_INDICATORS_FULL.xlsx", trg_years = target_years)

income_data <- get_income_data( data_file_path = "input_data/wiidglobal_6.xlsx", filters = list(year = target_years, "incomegroup" = possible_incomegroups))

population_gdp <- inner_join(population_data, income_data, by = c("c3", "year")) |>
  group_by(c3) |> 
  arrange(year) |>
  mutate(popu_dif = lead(population) - population) |> 
  ungroup()

population_gdp <- afegir_desigualtat_full_data(population_gdp, group_cols = year)
population_gdp <- population_gdp |> filter(year %in% target_years)

population_gdp <- population_gdp |> group_by(year) |> mutate( "if_{ge_theta}" := if_discret(
  ge = .data[[ge_theta]], ge_global = .data[[paste0(ge_theta, "_global")]],
  gdp = gdp, gdp_global = mu_global,
  tot_popu = total_population) ) |> ungroup()

save_to_excel(data = population_gdp, sheet = "Popu_gdp_if", excel_path="results/b_if_data.xlsx", overwritte = TRUE)

# Xaraxa de parells de païssos
countries_grid <- population_gdp |>
  distinct(year, c3) |>
  rename(c3_orig = c3) |>
  inner_join(
    population_gdp |> distinct(year, c3) |> rename(c3_dest = c3),
    by = "year", relationship = "many-to-many"
  )

countries_grid <- countries_grid |> 
  left_join(
    population_gdp |> select(c3, year, ge0, ge1, ge2, gdp, incomegroup, mu_global, ge0_global, ge1_global, ge2_global, total_population), 
    by = c("c3_orig" = "c3", "year" = "year")
  ) |>
  rename(x_ge0 = ge0, x_ge1 = ge1, x_ge2 = ge2, x_gdp = gdp, x_incomegroup = incomegroup)

countries_grid <- countries_grid |>
  left_join(
    population_gdp |> select(c3, year, ge0, ge1, ge2, gdp, incomegroup), 
    by = c("c3_dest" = "c3", "year" = "year")
  ) |>
  rename(y_ge0 = ge0, y_ge1 = ge1, y_ge2 = ge2, y_gdp = gdp, y_incomegroup = incomegroup)

countries_grid <- countries_grid |> 
  group_by(year) |> 
  mutate(
    "bif_{ge_theta}" := bif_discret(
      mu_i = x_gdp, mu_j = y_gdp, mu = mu_global,
      ge_i = .data[[x_ge_theta]], ge_j = .data[[y_ge_theta]], 
      ge = .data[[paste0(ge_theta, "_global")]],
      tot_popu = total_population
    )
  ) |> ungroup()

for(yr in target_years){
  save_to_excel(data = countries_grid |> filter(year == yr), sheet = paste0("bif_", yr), excel_path="results/b_if_data.xlsx", overwritte = TRUE)
}
