# This script estimates the contributions of GDP, within-country inequality,
# migration and natural population growth to changes in global income inequality using counterfactual decompositions.

## 0. SET UP
# Set up the common enviornment and load the functionality in /R folder.
source("00_setup.R")
library("arrangements")

# Set up common variables.
flows_estimates <-  c("sd_drop_neg", "da_min_open", "sd_rev_neg", "mig_rate", "da_min_closed", "da_pb_closed")
target_years <- seq(from = 1990, to = 2023, by = 5)

permutations(r = 3, n = 3, v=1:3)

## 1. LOAD AND PREPARE DATA

migration_table <- data.frame(read.csv("input_data/bilat_mig.csv"))
migration_table <- migration_table |> rename(year = year0, c3_orig = orig, c3_dest = dest)

population_data <- get_population_data(data_file_path = "input_data/WPP2024_GEN_F01_DEMOGRAPHIC_INDICATORS_FULL.xlsx", trg_years = target_years)

income_data <- get_income_data( data_file_path = "input_data/wiidglobal_6.xlsx", filters = list(year = target_years))

# Join the population and income (and inequalities within-country) databases. And add the global data for each year (total population, inequality and gdp.)

population_gdp <- inner_join(population_data, income_data, by = c("c3" , "year") )

population_gdp <- add_global_data(population_gdp, year)

# Filter out countries that are not common in both data frames.

common_countries <- intersect( population_gdp$c3, migration_table$c3_orig )
migration_table <- migration_table |> filter(c3_orig %in% common_countries, c3_dest %in% common_countries) |> arrange(year, c3_orig, c3_dest) |> na.omit()

population_gdp <- population_gdp |> filter(c3 %in% common_countries) |> group_by(c3) |> arrange(year) |>
  mutate( popu_dif = lead(population) - population) |> ungroup()

## 2. CALCULATE COUNTERFACTUALS SCENARIOS

# Creates a matrix in which each row represents a combination of 0s and 1s of length 4 (e.g. (0,0,1,1), (0,1,1,1), ...).
# There are 2^4 = 16 possible combinations, resulting in a 16x4 matrix.
permus_matrix <- permuteGeneral(c(0,1), 4, TRUE)

# Enters a loop to conduct the counterfactual study for each migration flows estimates available.
for(flow in flows_estimates){

 # Aggregates total emigration for each country (c3_orig).
  migration_contribution_out <- migration_table |> group_by(year, c3_orig) |>
    summarise( mig_out = sum(.data[[flow]]), .groups = "drop") |>
    rename(c3 = c3_orig)
  # Aggregates total immigration for each country (c3_dest).
  migration_contribution_in <- migration_table |> group_by(year, c3_dest) |>
    summarise( mig_in = sum(.data[[flow]]), .groups = "drop") |>
    rename(c3 = c3_dest)
  # Computes net migration for each country (immigration - emigration).
  migration_contribution <- migration_contribution_out |> left_join(migration_contribution_in, by = c("c3", "year")) |>
    mutate( mig_total = mig_in - mig_out )

  # Filtering up to 2015, that contains net migration during the period 2015-2020.
  migration_countries <- migration_contribution |>
    filter(year %in% target_years[target_years <= 2015]) |>
    distinct(c3, year) |>
    count(c3) |>
    filter(n == length(target_years[target_years <= 2015])) |>
    pull(c3)
  # Filter out countries that might not be present in both data sets.
  countries <- intersect( population_gdp$c3, migration_countries )
  population_gdp_mig <- population_gdp |> filter(c3 %in% countries) |> 
    left_join(migration_contribution |> filter(c3 %in% countries), by= c("c3", "year")) |>
    mutate( nat_total = popu_dif - mig_total ) |> arrange(year, c3)

  # Initialize dataset
  counterfactuals = data.frame(
    Delta_BL = numeric(),
    Delta_WL = numeric(),
    Delta_ML = numeric(),
    Delta_NL = numeric(),
    L_theil_within = numeric(),
    L_theil_between = numeric(),
    L_theil = numeric(),
    stringsAsFactors = FALSE)
  
  for (i in seq(from = 1990, to = 2015, by = 5)){
  # For example, if i = 1990; this calculates the L-theil or MLD index for all possible combinations of variables in 1990 and 1995.
  # The variables are the GDP (B), the Within-country inequality (W) and the population, which is divided in Migration (M) and Natural (N) population growth.
  # The possible combinations of variables in 1990 and 1995, result from each combination of 0 and 1.
  # For (0,1,0,1), the L_theil is evaluated with the GDP OF 1990, with the within-country inequality of 1995, with the Migration of 1990 and the Natural growth of 1995.
    for (j in 1:nrow(permus_matrix)){
      Delta_BL <- as.numeric(i+5*permus_matrix[j,1])
      Delta_WL <- as.numeric(i+5*permus_matrix[j,2])
      popu_year <- as.numeric(i)
  
      gdp_data <- population_gdp_mig |> filter(year == Delta_BL) |> arrange(c3)
      ge_data <- population_gdp_mig |> filter(year == Delta_WL) |> arrange(c3)
      pop_data <- population_gdp_mig |> filter(year == popu_year) |> arrange(c3) |> 
        mutate( population = population + mig_total*permus_matrix[j,3] + nat_total*permus_matrix[j,4] )
  
      l <- calcular_desigualtat_data_by_vars(gdp_data$gdp, ge_data$ge0, pop_data$population, tipus = "L_theil")

      row <- c(Delta_BL, Delta_WL, popu_year+5*permus_matrix[j,3], popu_year+5*permus_matrix[j,4], unlist(l))
      index_cf <- nrow(counterfactuals) + 1
      counterfactuals[index_cf, ] <- row
      }
    }
  
  counterfactuals <- counterfactuals |> distinct()
  
  index_types <- c("L_theil")
  group <- c("Delta_BL", "Delta_WL", "Delta_ML", "Delta_NL")
  
  graph <- create_graph(permus_matrix)
  years_seq <- seq(from = 1990, to = 2015, by = 5)
  
  all_differences <- years_seq |> map_dfr(~get_contributions(counterfactuals, group, graph, permus_matrix, .x, index_types, year_skip=5)) |>
    arrange(year, Index) |>
    select(year, Index, Contribution_group, Delta) |>
    mutate(Years = sprintf("%s - %s", year, as.numeric(year) + 5), mig_estimate_type = flow)
  
  sum_data <- all_differences |> group_by(year, Years, Index) |>
    summarise(Total_Delta = sum(Delta), .groups = "drop") |>
    mutate(mig_estimate_type = flow)
  
  save_to_excel(data = all_differences, sheet = "all_differences", excel_path="results/counterfactuals_data.xlsx", overwritte = FALSE)
  save_to_excel(data = sum_data, sheet = "total_differences", excel_path="results/counterfactuals_data.xlsx", overwritte = FALSE)

  population_gdp_mig <- population_gdp_mig |> select(-any_of(c("mig_in", "mig_out", "mig_total", "nat_total")))

}
