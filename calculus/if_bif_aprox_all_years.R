# This script approximates the contributions of natural population growth and international migration
# to changes in global income inequality using influence functions, disaggregated by income group.

## 0. SET UP
# Set up the common environment and load the functions in the /R folder.
source("00_setup.R")

# Set up common variables.
target_years <- seq(from = 1990, to = 2023, by = 1)
analysis_years <- target_years[target_years<=2022]
index_types <- c("L_theil")
flows_estimates <- "mig_prev"
possible_incomegroups <- c("Low income", "Lower middle income", "Upper middle income", "High income")
theta_index <- 0
ge_theta <- paste0("ge", theta_index)
x_ge_theta <- paste0("x_", ge_theta)
y_ge_theta <- paste0("y_", ge_theta)
permus_matrix <- permuteGeneral(c(0,1), 4, TRUE)
graph <- create_graph(permus_matrix)
group <- c("Delta_BL", "Delta_WL", "Delta_ML", "Delta_NL")

## 1. LOAD AND PREPARE DATA

migration_table <- get_migration_data("input_data/mig_bilateral.csv") |> filter(year %in% target_years)

population_data <- get_population_data( data_file_path = "input_data/WPP2024_GEN_F01_DEMOGRAPHIC_INDICATORS_FULL.xlsx", trg_years = target_years)

income_data <- get_income_data( data_file_path = "input_data/wiidglobal_6.xlsx", filters = list(year = target_years, "incomegroup" = possible_incomegroups))

# Join the population and income (including within-country inequality) databases. Add global data for each year (total population, inequality and GDP).

population_gdp <- inner_join(population_data, income_data, by = c("c3" , "year") )

population_gdp <- add_global_data(population_gdp, year)

# Filter out countries that are not common to both datasets.

common_countries <- intersect( population_gdp$c3, union(migration_table$c3_orig, migration_table$c3_dest ) )
migration_table <- migration_table |> filter(c3_orig %in% common_countries, c3_dest %in% common_countries)  |> arrange(year, c3_orig, c3_dest) |> na.omit()

population_gdp <- population_gdp |> filter(c3 %in% common_countries) |> group_by(c3) |> arrange(year) |>
  mutate( popu_dif = lead(population) - population) |> ungroup()

migration_contribution_out <- migration_table |> group_by(year, c3_orig) |>
  summarise( mig_out = sum(.data[[flows_estimates]]), .groups = "drop") |>
  rename(c3 = c3_orig)
migration_contribution_in <- migration_table |> group_by(year, c3_dest) |>
  summarise( mig_in = sum(.data[[flows_estimates]]), .groups = "drop") |>
  rename(c3 = c3_dest)
migration_contribution <- migration_contribution_out |> left_join(migration_contribution_in, by = c("c3", "year")) |>
  mutate( mig_total = (mig_in - mig_out) )

migration_contribution <- migration_contribution |> drop_na()
countries <- intersect(population_gdp$c3, migration_contribution$c3)

population_gdp_mig <- population_gdp |> filter(c3 %in% countries) |> left_join(migration_contribution |> filter(c3 %in% countries), by= c("c3", "year")) |>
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

# Calculate the Influence Function for each country.

population_gdp_mig <- population_gdp_mig |> group_by(year) |> mutate( "if_{ge_theta}" := if_discret(
  ge = .data[[ge_theta]], ge_global = .data[[paste0(ge_theta, "_global")]],
  gdp = gdp, gdp_global = mu_global,
  tot_popu = total_population) ) |> ungroup()

# Multiply and aggregate the results to approximate the contribution of natural growth to changes in global inequality.

natality_contribution <- population_gdp_mig |> group_by(year) |>
  summarise( nat_aprox = sum(nat_total * .data[[paste0("if_", ge_theta)]] * 100 ) , .groups = "drop")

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

# Multiply and aggregate the results to approximate the contribution of migration to changes in global inequality.

migration_contribution <- migration_table |> 
  inner_join(countries_grid, by = c("year", "c3_orig", "c3_dest")) |> na.omit() |>  
  group_by(year) |> summarise(mig_aprox = sum(.data[[flows_estimates]] * .data[[paste0("bif_", ge_theta)]] * 100), .groups = "drop")

mig_nat_tots_aprox <- migration_contribution |> left_join(natality_contribution, by = "year")

# Split the data by years.
data_by_year <- split(population_gdp_mig, population_gdp_mig$year)

# Initialize a list to store the counterfactuals
counterfactuals <- vector("list", nrow(permus_matrix) * length(analysis_years))
index_cf <- 1

for (i in analysis_years){

# For example, if i = 1990; this calculates the L-theil or MLD index for all possible combinations of variables in 1990 and 1995.
# The variables are the GDP (B), the Within-country inequality (W) and the population, which is divided in Migration (M) and Natural (N) population growth.
# The possible combinations of variables in 1990 and 1995, result from each combination of 0 and 1.
# For (0,1,0,1), the L_theil is evaluated with the GDP OF 1990, with the within-country inequality of 1995, with the Migration of 1990 and the Natural growth of 1995.

  for (j in 1:nrow(permus_matrix)){
    Delta_BL <- as.numeric(i+permus_matrix[j,1])
    Delta_WL <- as.numeric(i+permus_matrix[j,2])
    popu_year <- as.numeric(i)

    gdp_data <- data_by_year[[as.character(Delta_BL)]]
    ge_data <- data_by_year[[as.character(Delta_WL)]]
    pop_data <- data_by_year[[as.character(popu_year)]] |> 
      mutate( population = population + mig_total*permus_matrix[j,3] + nat_total*permus_matrix[j,4] )

    l <- calcular_desigualtat_data_by_vars(gdp_data$gdp, ge_data$ge0, pop_data$population, tipus = "L_theil")

    row <- c(Delta_BL, Delta_WL, popu_year+permus_matrix[j,3], popu_year+permus_matrix[j,4], unlist(l))
    counterfactuals[[index_cf]] <- row
    index_cf <- index_cf + 1
    }
  }

counterfactuals <- as.data.frame(do.call(rbind, counterfactuals)) |> distinct()
names(counterfactuals) <- c( "Delta_BL", "Delta_WL", "Delta_ML", "Delta_NL", "L_theil_within", "L_theil_between", "L_theil" )

# For each year, the functions get_contributions is ran. This returns the contribution of each variable in the L-theil
# index variance. Please check the code in measures_utils.R for more detail on these computations.
all_differences <- analysis_years |> map_dfr(~get_contributions(counterfactuals, group, graph, permus_matrix, .x, index_types, year_skip=1)) |>
  arrange(year, Index) |>
  select(year, Index, Contribution_group, Delta)

migration_natality_diff <- all_differences |> filter(Contribution_group %in% c("Migration", "Natality")) |> 
  mutate(Delta = Delta*100, year = as.numeric(year)) |> pivot_wider(names_from = Contribution_group, values_from = Delta, values_fill = 0)

scatter_data <- migration_natality_diff |> left_join(mig_nat_tots_aprox, by= "year")

# Compute the pearson correlation coefficients between the BIF and IF aproximates of the miration and natural growth effects and the actual counterfactual.
correlation_results <- data.frame(
  variables = c("Migration", "Natality"), 
  pearson_corr = c(cor(scatter_data$Migration, scatter_data$mig_aprox) ,
                    cor(scatter_data$Natality, scatter_data$nat_aprox))
  )

## 3. STORE THE RESULTS

save_to_excel(data = scatter_data, sheet = "nat_mig_aprox_real", excel_path = "results/scatters_abel_data.xlsx", overwritte = TRUE )
save_to_excel(data = correlation_results, sheet = "aprox_real_correlations", excel_path = "results/scatters_abel_data.xlsx", overwritte = TRUE )
