# This script calculates the influence functions and bilateral influence functions of population growth in inequality
# measures for countries in selected years.

## 0. SET UP
# Set up the common enviornment and load the functionality in /R folder.
source("00_setup.R")

# Set up common variables.
target_years <- c(1990, 2000, 2010, 2015, 2023)
possible_incomegroups <- c("Low income", "Lower middle income", "Upper middle income", "High income")
theta_index <- 0
ge_theta <- paste0("ge", theta_index)
x_ge_theta <- paste0("x_", ge_theta)
y_ge_theta <- paste0("y_", ge_theta)

population_data <- get_population_data( data_file_path = "input_data/WPP2024_GEN_F01_DEMOGRAPHIC_INDICATORS_FULL.xlsx", trg_years = target_years)

income_data <- get_income_data( data_file_path = "input_data/wiidglobal_6.xlsx", filters = list(year = target_years, "incomegroup" = possible_incomegroups))

# Join the population and income (and inequalities within-country) databases. And add the global data for each year (total population, inequality and gdp.)

population_gdp <- inner_join(population_data, income_data, by = c("c3" , "year") ) |> add_global_data(population_gdp, year)

# Create a grid by cross-joining each country with every other country in each year. The resulting dataset contains one row for each possible pair of countries.
# Within each pair, one country is designated as the origin (c3_orig) and the other as the destination (c3_dest)

countries_grid <- population_gdp |>
  distinct(year, c3) |>
  rename(c3_orig = c3) |>
  inner_join(
    population_gdp |> distinct(year, c3) |> rename(c3_dest = c3),
    by = "year", relationship = "many-to-many"
  )

# Add the prefix x_ to all variables corresponding to the origin country.

countries_grid <- countries_grid |> 
  left_join(
    population_gdp |> select(c3, year, ge0, ge1, ge2, gdp, incomegroup, mu_global, ge0_global, ge1_global, ge2_global, total_population), 
    by = c("c3_orig" = "c3", "year" = "year")
  ) |>
  rename(x_ge0 = ge0, x_ge1 = ge1, x_ge2 = ge2, x_gdp = gdp, x_incomegroup = incomegroup)

# Add the prefix y_ to all variables corresponding to the destination country.

countries_grid <- countries_grid |>
  left_join(
    population_gdp |> select(c3, year, ge0, ge1, ge2, gdp, incomegroup), 
    by = c("c3_dest" = "c3", "year" = "year")
  ) |>
  rename(y_ge0 = ge0, y_ge1 = ge1, y_ge2 = ge2, y_gdp = gdp, y_incomegroup = incomegroup)

# Calculate the Influence Function for each country.

population_gdp <- population_gdp |> group_by(year) |> mutate( "if_{ge_theta}" := if_discret(
  ge = .data[[ge_theta]], ge_global = .data[[paste0(ge_theta, "_global")]],
  gdp = gdp, gdp_global = mu_global,
  tot_popu = total_population) ) |> ungroup()

# Calculate the Bilateral Influence Function for each pair of countries.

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

## 3. STORE THE RESULTS

save_to_excel(data = population_gdp, sheet = "Popu_gdp_if", excel_path="results/b_if_data.xlsx", overwritte = TRUE)

# Now each year is saved under a different sheet becasue the extention of the dataset is such that it might cause conflict when oppened.
data_by_year <- split(population_gdp_mig, population_gdp_mig$year)
for(yr in target_years){
  save_to_excel(data = data_by_year[[as.character(yr)]], sheet = paste0("bif_", yr), excel_path="results/b_if_data.xlsx", overwritte = TRUE)
}
