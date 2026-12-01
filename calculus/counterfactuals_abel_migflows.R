#=====================================

#=====================================

## 0. SET UP
# Set up the commun enviorment and load the functionality in /R folder.
source("00_setup.R")

index_types <- c("L_theil", "T_theil", "CV2_theil")
flows_estiamtes <- "mig_prev"
target_years <- seq(from = 1990, to = 2023, by = 5)
target_years <- c(target_years, 2023)

migration_table <- data.frame(read.csv("input_data/mig_bilateral.csv"))
migration_table <- migration_table |> rename(year = Year, c3_orig = `Origin.ISO`, c3_dest = `Destination.ISO`) |> select( -X)

migration_table <- migration_table |> mutate(period = 5 * floor(year / 5)) |>
  group_by(c3_orig, c3_dest, period) |>
  summarise(mig_prev = sum(mig_prev, na.rm = TRUE), .groups = "drop") |> rename( year = period) |> ungroup()

population_data <- get_population_data(data_file_path = "input_data/WPP2024_GEN_F01_DEMOGRAPHIC_INDICATORS_FULL.xlsx", trg_years = target_years)

income_data <- get_income_data( data_file_path = "input_data/wiidglobal_6.xlsx", filters = list(year = target_years))

income_population_join <- inner_join(population_data, income_data, by = c("c3" , "year") ) |>
  group_by(year) |>
  mutate(population_share = population / sum(population)) |>
  ungroup()

permus_matrix <- permuteGeneral(c(0,1), 4, TRUE)

income_population_join <- afegir_desigualtat_full_data(income_population_join, year)

common_countries <- intersect( income_population_join$c3, migration_table$c3_orig )
migration_table <- migration_table |> filter(c3_orig %in% common_countries, c3_dest %in% common_countries)  |> arrange(year, c3_orig, c3_dest) |> na.omit()

income_population_join <- income_population_join |> filter(c3 %in% common_countries)

migration_contribution_out <- migration_table |> group_by(year, c3_orig) |>
  summarise( mig_out = sum(.data[[flows_estiamtes]]), .groups = "drop") |>
  rename(c3 = c3_orig)
migration_contribution_in <- migration_table |> group_by(year, c3_dest) |>
  summarise( mig_in = sum(.data[[flows_estiamtes]]), .groups = "drop") |>
  rename(c3 = c3_dest)
migration_contribution <- migration_contribution_out |> left_join(migration_contribution_in) |>
  mutate( mig_total = (mig_in - mig_out) )

income_population_join <- income_population_join |> group_by(c3) |> arrange(year) |>
  mutate( popu_dif = lead(population) - population) |> ungroup()

migration_contribution <- migration_contribution |> drop_na()

countries <- intersect(income_population_join$c3, migration_contribution$c3)
income_population_join <- income_population_join |> filter(c3 %in% countries) |> left_join(migration_contribution |> filter(c3 %in% countries), by= c("c3", "year")) |>
  mutate( nat_total = popu_dif - mig_total ) |> arrange(year, c3)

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

  for (j in 1:nrow(permus_matrix)){
    Delta_BL <- as.numeric(i+5*permus_matrix[j,1])
    Delta_WL <- as.numeric(i+5*permus_matrix[j,2])
    popu_year <- as.numeric(i)

    gdp_data <- income_population_join |> filter(year == Delta_BL) |> arrange(c3)
    ge_data <- income_population_join |> filter(year == Delta_WL) |> arrange(c3)
    pop_data <- income_population_join |> filter(year == popu_year) |> arrange(c3) |> 
      mutate( population = population + mig_total*permus_matrix[j,3] + nat_total*permus_matrix[j,4] )

    l <- calcular_desigualtat_data_by_vars(gdp_data$gdp, ge_data$ge0, pop_data$population, tipus = "L_theil")

    row <- c(Delta_BL, Delta_WL, popu_year+5*permus_matrix[j,3], popu_year+5*permus_matrix[j,4], unlist(l))
    index_cf <- nrow(counterfactuals) + 1
    counterfactuals[index_cf, ] <- row
    }
  }

for (j in 1:nrow(permus_matrix)){
  Delta_BL <- as.numeric(2020+3*permus_matrix[j,1])
  Delta_WL <- as.numeric(2020+3*permus_matrix[j,2])
  popu_year <- as.numeric(2020)

  gdp_data <- income_population_join |> filter(year == Delta_BL) |> arrange(c3)
  ge_data <- income_population_join |> filter(year == Delta_WL) |> arrange(c3)
  pop_data <- income_population_join |> filter(year == popu_year) |> arrange(c3) |> 
    mutate( population = population + mig_total*permus_matrix[j,3] + nat_total*permus_matrix[j,4] )

  l <- calcular_desigualtat_data_by_vars(gdp_data$gdp, ge_data$ge0, pop_data$population, tipus = "L_theil")

  row <- c(Delta_BL, Delta_WL, popu_year+3*permus_matrix[j,3], popu_year+3*permus_matrix[j,4], unlist(l))
  index_cf <- nrow(counterfactuals) + 1
  counterfactuals[index_cf, ] <- row
  }

counterfactuals <- counterfactuals |> distinct()

index_types <- c("L_theil")
group <- c("Delta_BL", "Delta_WL", "Delta_ML", "Delta_NL")

graph <- create_graph(permus_matrix)
years_seq <- seq(from = 1990, to = 2015, by = 5)

all_differences <- years_seq |> map_dfr(~get_contributions(counterfactuals, group, graph, permus_matrix, .x, index_types, year_skip=5)) |>
  arrange(year, Index) |>
  select(year, Index, Contribution_group, Delta) |>
  mutate(Years = sprintf("%s - %s", year, as.numeric(year) + 5), mig_estimate_type = flows_estiamtes)

difference_23 <- get_contributions(counterfactuals, group, graph, permus_matrix, 2020, index_types, year_skip=3) |>
  arrange(year, Index) |>
  select(year, Index, Contribution_group, Delta) |>
  mutate(Years = sprintf("%s - %s", year, as.numeric(year) + 3), mig_estimate_type = flows_estiamtes)

all_differences <- bind_rows(all_differences, difference_23)

sum_data <- bind_rows(all_differences, difference_23) |>
  group_by(year, Years, Index) |> summarise(Total_Delta = sum(Delta), .groups = "drop") |>
  mutate(mig_estimate_type = flows_estiamtes)

save_to_excel(data = all_differences, sheet = "all_differences", excel_path = "results/counterfactuals_data.xlsx", overwritte = FALSE)
save_to_excel(data = sum_data, sheet = "total_differences", excel_path = "results/counterfactuals_data.xlsx", overwritte = FALSE)
