source("00_setup.R")

target_years <- seq(from = 1990, to = 2023, by = 1)

# Standard variables
index_types <- c("L_theil", "T_theil", "CV2_theil")
flows_estimates <- "mig_prev"
possible_incomegroups <- c("Low income", "Lower middle income", "Upper middle income", "High income")
theta_index <- 0
ge_theta <- paste0("ge", theta_index)
x_ge_theta <- paste0("x_", ge_theta)
y_ge_theta <- paste0("y_", ge_theta)

migration_table <- get_migration_data("input_data/mig_bilateral.csv") |> filter(year %in% target_years)

population_data <- get_population_data( data_file_path = "input_data/WPP2024_GEN_F01_DEMOGRAPHIC_INDICATORS_FULL.xlsx", trg_years = target_years)

income_data <- get_income_data( data_file_path = "input_data/wiidglobal_6.xlsx", filters = list(year = target_years, "incomegroup" = possible_incomegroups))

population_gdp <- inner_join(population_data, income_data, by = c("c3", "year")) |>
  group_by(year) |>
  mutate(population_share = population / sum(population)) |>
  ungroup() |>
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

mig_income_popu_table <- migration_table |> 
  inner_join(countries_grid, by = c("year", "c3_orig", "c3_dest")) |> 
  na.omit()

migration_bif_contribution <- mig_income_popu_table |> 
  group_by(year, x_incomegroup, y_incomegroup) |>
  summarise(mig_ge = sum(.data[[flows_estimates]] * .data[[paste0("bif_", ge_theta)]] * 100), .groups = "drop")

migration_contr_sums <- migration_bif_contribution |> group_by(year) |> summarise(mig_aprox = sum(mig_ge))

# contrufactuals estiamtion of migration

index_types <- c("L_theil", "T_theil", "CV2_theil")
flows_estiamtes <- "mig_prev"

migration_table <- data.frame(read.csv("input_data/mig_bilateral.csv"))
migration_table <- migration_table |> rename(year = Year, c3_orig = `Origin.ISO`, c3_dest = `Destination.ISO`) |> select( -X) |> filter(year %in% target_years)

permus_matrix <- permuteGeneral(c(0,1), 4, TRUE)

cross_countries_popu_income <- population_gdp |> group_by(year, total_population, mu_global, ge0_global, ge1_global, ge2_global) |>
  reframe( cross_join(pick(everything()), pick(everything()), suffix = c("_orig", "_dest"))) |> ungroup()

common_countries <- intersect( cross_countries_popu_income$c3_orig, migration_table$c3_orig )
migration_table <- migration_table |> filter(c3_orig %in% common_countries, c3_dest %in% common_countries)

cross_countries_popu_income <- cross_countries_popu_income |> filter(c3_orig %in% common_countries, c3_dest %in% common_countries)

mig_income_popu_table <- migration_table |> left_join(cross_countries_popu_income, by = c("year", "c3_orig", "c3_dest")) |> arrange(year, c3_orig, c3_dest) |> na.omit()

migration_contribution_out <- mig_income_popu_table |> group_by(year, c3_orig) |>
  summarise( mig_out = sum(.data[[flows_estiamtes]]), .groups = "drop") |>
  rename(c3 = c3_orig)
migration_contribution_in <- mig_income_popu_table |> group_by(year, c3_dest) |>
  summarise( mig_in = sum(.data[[flows_estiamtes]]), .groups = "drop") |>
  rename(c3 = c3_dest)
migration_contribution <- migration_contribution_out |> left_join(migration_contribution_in, by= c("c3", "year")) |>
  mutate( mig_total = (mig_in - mig_out) )

migration_contribution <- migration_contribution |> drop_na() |> group_by(c3) |> ungroup()

countries <- intersect(population_gdp$c3, migration_contribution$c3)
population_gdp <- population_gdp |> filter(c3 %in% countries) |> left_join(migration_contribution |> filter(c3 %in% countries), by= c("c3", "year")) |>
  mutate( nat_total = popu_dif - mig_total ) |> arrange(year, c3)

natality_contribution <- population_gdp |> group_by(year, incomegroup) |> summarise( nat_cntb = sum(nat_total * .data[[paste0("if_", ge_theta)]] * 100 ) , .groups = "drop")
natality_contr_sums <- natality_contribution |> group_by(year) |> summarise(nat_aprox = sum(nat_cntb))

mig_nat_tots_aprox <- migration_contr_sums |> left_join(natality_contr_sums, by = "year")

counterfactuals = data.frame(
  GDP = numeric(),
  GE = numeric(),
  Migration = numeric(),
  Natality = numeric(),
  L_theil_within = numeric(),
  L_theil_between = numeric(),
  L_theil = numeric(),
  stringsAsFactors = FALSE)

for (i in seq(from = 1990, to = 2022, by = 1)){

  for (j in 1:nrow(permus_matrix)){
    GDP <- as.numeric(i+permus_matrix[j,1])
    GE <- as.numeric(i+permus_matrix[j,2])
    popu_year <- as.numeric(i)

    gdp_data <- population_gdp |> filter(year == GDP) |> arrange(c3)
    ge_data <- population_gdp |> filter(year == GE) |> arrange(c3)
    pop_data <- population_gdp |> filter(year == popu_year) |> arrange(c3) |> 
      mutate( population = population + mig_total*permus_matrix[j,3] + nat_total*permus_matrix[j,4] )

    l <- calcular_desigualtat_data_by_vars(gdp_data$gdp, ge_data$ge0, pop_data$population, tipus = "L_theil")

    row <- c(GDP, GE, popu_year+permus_matrix[j,3], popu_year+permus_matrix[j,4], unlist(l))
    index_cf <- nrow(counterfactuals) + 1
    counterfactuals[index_cf, ] <- row
    }
  }

counterfactuals <- counterfactuals |> distinct()

index_types <- c("L_theil")
group <- c("GDP", "GE", "Migration", "Natality")

graph <- create_graph(permus_matrix)
years_seq <- seq(from = 1990, to = 2021, by = 1)

all_differences <- years_seq |> map_dfr(~get_contributions(counterfactuals, group, graph, permus_matrix, .x, index_types, year_skip=1)) |>
  arrange(year, Index) |>
  select(year, Index, Contribution_group, Delta)

migration_natality_tots <- all_differences |> filter(Contribution_group %in% c("Migration", "Natality")) |> 
  mutate(Delta = Delta*100, year = as.numeric(year)) |> pivot_wider(names_from = Contribution_group, values_from = Delta, values_fill = 0)

scatter_data <- migration_natality_tots |> left_join(mig_nat_tots_aprox, by= "year")

correlation_results <- data.frame(
  variables = c("Migration", "Natality"), 
  pearson_corr = c(cor(scatter_data$Migration, scatter_data$mig_aprox) ,
                    cor(scatter_data$Natality, scatter_data$nat_aprox))
  )

save_to_excel(data = scatter_data, sheet = "nat_mig_aprox_real", excel_path = "results/scatters_abel_data.xlsx", overwritte = TRUE )
save_to_excel(data = correlation_results, sheet = "aprox_real_correlations", excel_path = "results/scatters_abel_data.xlsx", overwritte = TRUE )
