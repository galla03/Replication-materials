# This script approximates the contributions of natural population growth and international migration
# to changes in global income inequality using influence functions, disaggregated by income group.

## 0. SET UP
# Set up the common environment and load the functions in the /R folder.
source("00_setup.R")

# Set up common variables.
trg_years_mig <- seq(from = 2018, to = 2023, by = 1)
target_years <- c(2018, 2023)
flows_estimates <- "mig_prev"
possible_incomegroups <- c("Low income", "Lower middle income", "Upper middle income", "High income")
theta_index <- 0
ge_theta <- paste0("ge", theta_index)
x_ge_theta <- paste0("x_", ge_theta)
y_ge_theta <- paste0("y_", ge_theta)

## 1. LOAD AND PREPARE DATA

migration_table <- get_migration_data("input_data/mig_bilateral.csv") |> filter(year %in% trg_years_mig) |> 
  mutate(period = if_else( abs(year - 1990) <= abs(year - 2018), 1990, 2018 ) ) |>
  group_by(c3_orig, c3_dest, period) |>
  summarise(mig_prev = sum(mig_prev, na.rm = TRUE), .groups = "drop") |> rename(year = period) |> ungroup()

population_data <- get_population_data(data_file_path = "input_data/WPP2024_GEN_F01_DEMOGRAPHIC_INDICATORS_FULL.xlsx", trg_years = target_years)

income_data <- get_income_data( data_file_path = "input_data/wiidglobal_6.xlsx", filters = list(year = target_years)) |>
  group_by(year) |> 
  # mutate(c3 = fct_reorder(as.factor(c3), gdp)) |> arrange(year, gdp) |> ungroup() |>
  mutate(
    c3 = fct_reorder(as.factor(c3), gdp),
    quartile = floor((rank(gdp, ties.method = "first") - 1) * 4 / n()) + 1,
    incomegroup = factor( quartile, levels = c(1, 2, 3, 4), labels = possible_incomegroups )
  ) |> ungroup() |>
  arrange(year, incomegroup, gdp)

# Join the population and income (including within-country inequality) databases. Add global data for each year (total population, inequality and GDP).

population_gdp <- inner_join(population_data, income_data, by = c("c3" , "year") )

population_gdp <- add_global_data(population_gdp, year)

# Filter out countries that are not common to both datasets.

common_countries <- intersect( population_gdp$c3, union(migration_table$c3_orig, migration_table$c3_dest) )
migration_table <- migration_table |> filter(c3_orig %in% common_countries, c3_dest %in% common_countries)  |> arrange(year, c3_orig, c3_dest) |> na.omit()

population_gdp <- population_gdp |> filter(c3 %in% common_countries) |> group_by(c3) |> arrange(year) |>
  mutate( popu_dif = lead(population) - population) |> ungroup()

migration_contribution_out <- migration_table |> group_by(year, c3_orig) |>
  summarise( mig_out = sum(.data[[flows_estimates]]), .groups = "drop") |>
  rename(c3 = c3_orig)
migration_contribution_in <- migration_table |> group_by(year, c3_dest) |>
  summarise( mig_in = sum(.data[[flows_estimates]]), .groups = "drop") |>
  rename(c3 = c3_dest)
migration_contribution <- migration_contribution_out |> left_join(migration_contribution_in, by = c("year", "c3")) |>
  mutate( mig_total = (mig_in - mig_out) )

migration_contribution <- migration_contribution |> drop_na()
countries <- intersect(population_gdp$c3, migration_contribution$c3)

population_gdp <- population_gdp |> filter(c3 %in% countries) |> left_join(migration_contribution |> filter(c3 %in% countries), by= c("c3", "year")) |>
  mutate( nat_total = popu_dif - mig_total ) |> arrange(year, c3)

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

# Calculate the Influence Function for each country and multiply it by its natural population growth.
# The results are aggregated by incomegroup to approximate the contribution of natural population growth to changes in global inequality.
 
population_gdp <- population_gdp |> group_by(year) |> mutate( "if_{ge_theta}" := if_discret(
  ge = .data[[ge_theta]], ge_global = .data[[paste0(ge_theta, "_global")]],
  gdp = gdp, gdp_global = mu_global,
  tot_popu = total_population) )

natality_if_contribution <- population_gdp |> group_by( year, incomegroup ) |>
  summarise(nat_ge = sum(nat_total * .data[[paste0("if_", ge_theta)]] * 100), .groups = "drop") |>
  mutate( incomegroup = factor(incomegroup, levels = possible_incomegroups) ) |>
  arrange(year, incomegroup)

# Calculate the Bilateral Influence Function for each pair of countries and multiply it by the corresponding bilateral migration flow.
# The results are aggregated by incomegroups (of the origin and destination) to approximate the contribution of migration to changes in global inequality.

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

migration_bif_contribution <- migration_table |> 
  inner_join(countries_grid, by = c("year", "c3_orig", "c3_dest")) |> na.omit() |> 
  group_by(year, x_incomegroup, y_incomegroup) |>
  summarise(mig_ge = sum(.data[[flows_estimates]] * .data[[paste0("bif_", ge_theta)]] * 100), .groups = "drop")

# Reshape the dataset to match the format of the tables presented in the article.

wide_migration_bif_ctrn <- migration_bif_contribution |> 
  mutate(
    y_incomegroup = factor(y_incomegroup, levels = possible_incomegroups),
    x_incomegroup = factor(x_incomegroup, levels = possible_incomegroups)
  ) |>
  pivot_wider(names_from = y_incomegroup, values_from = mig_ge, values_fill = 0) |>
  select(year, x_incomegroup, all_of(possible_incomegroups)) |>
  arrange(year, x_incomegroup) |>
  rename(origin = x_incomegroup)

## 3. STORE THE RESULTS

save_to_excel(data = wide_migration_bif_ctrn, sheet = "migration_times_bif", excel_path = "results/aproxs.xlsx", overwritte = TRUE)
save_to_excel(data = natality_if_contribution, sheet = "natality_times_if", excel_path = "results/aproxs.xlsx", overwritte = TRUE)
