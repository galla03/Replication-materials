Through the first section of the code, the population, income and inquealities, and migration flows are collected. The global gdp, the global GE(0), or global mean log deviation, the total population are calculated for each year in the data frames (using *afegir_desigualtat_full_data()*). Also, for each country and year, we calculate the population share:
```
group_by(year) |> 
    mutate(population_share = population / sum(population), [...] )
```
and population difference between the row year and the next:
```
group_by(c3) |> arrange(year) |>
    mutate( popu_dif = lead(population) - population) [...]
```
A loop is started, in the second section of the script, running for each of the migration flow estimates possible
In each iteration, the total migration for each country is calculated by aggregating the cases where the country was the origin:
```
migration_contribution_out <- migration_table |> group_by(year, c3_orig) |>
    summarise( mig_out = sum(.data[[flow]]), .groups = "drop")
```
and the cases where the country was the destination:
```
migration_contribution_in <- migration_table |> group_by(year, c3_dest) |>
    summarise( mig_in = sum(.data[[flow]]), .groups = "drop")
```
and computing the difference:
```
migration_contribution <- migration_contribution_out |> left_join(migration_contribution_in, by = c("c3", "year")) |>
    mutate( mig_total = mig_in - mig_out )
```

The next part, inside the same loop is meant to calculate the counterfactuals.

A data frame is initialized to store the value that the L_theil takes, evaluated with each possible combination of variables 
