# This file contains utilities regarding the evaluation of measures of inequalities, influence functions
# and other methods used in the article.

calcular_desigualtat_data_by_vars <- function(gdp_data, ge_data, pop_data, tipus = "L_theil") {

  pop_share <- pop_data / sum(pop_data)
  mu_global <- sum(gdp_data * pop_share)
  resultat <- switch(tipus,
    "L_theil" = {
      # Logaritmic Mean Deviation (L-Theil, and the only measure used in the article).
      lw <- (1/100) * sum(ge_data * pop_share)
      lb <- sum(log(mu_global / gdp_data) * pop_share)
      list(within = lw, between = lb, total = lw + lb)
    },
    "T_theil" = {
      # T-Theil (Not used in the article.)
      tw <- (1/100) * sum(ge_data * pop_share * (gdp_data / mu_global))
      tb <- sum((gdp_data / mu_global) * log(gdp_data / mu_global) * pop_share)
      list(within = tw, between = tb, total = tw + tb)
    },
    "CV2_theil" = {
      # Squared Coefficient of Variation (Not used in the article.)
      cv2w <- (1/100) * sum(pop_share * ge_data * (gdp_data / mu_global)^2)
      cv2b <- sum((gdp_data - mu_global)^2 * pop_share) / (mu_global^2)
      list(within = cv2w, between = cv2b, total = cv2w + cv2b)
    },
    stop("Tipus d'índex no vàlid") # Error si t'equivoques al escriure el nom
  )
  
  return(resultat)
}

# Adding global variables.
add_global_data <- function(data, group_cols) {
  data |> group_by(across({{ group_cols }})) |> mutate(
      mu_global = sum(gdp * population_share),    # Mean of GDP pc weighted by population
      total_population = sum(population),         # Total population
      # Unequality measures, as computed in the function above.
      ge0_global = sum(ge0 * population_share)/100 + sum(log(mu_global / gdp) * population_share),
      ge1_global = sum(ge1 * population_share * (gdp / mu_global))/100 + sum((gdp / mu_global) * log(gdp / mu_global) * population_share),
      ge2_global = sum(population_share * ge2 * (gdp / mu_global)^2)/100 + (1/2) * sum((gdp - mu_global)^2 * population_share) / (mu_global^2),
    ) |> ungroup()
}

# Creates the matrix that contains the weights of each differential that adds up in the variation of each counterfactual of the MLD index.
create_graph <- function(pmatrix) {

  nr <- nrow(pmatrix)
  nc <- ncol(pmatrix)
  n_ones <- rowSums(pmatrix)

  graph_matrix <- matrix(0, nrow = nr, ncol = nc)

  for(i in 1:(nr - 1)) {
    for(j in (i + 1):nr) {
      diff_vec <- abs(pmatrix[j, ] - pmatrix[i, ])
      if(sum(diff_vec) == 1) {
        weight <- factorial(n_ones[i])*factorial(nc-n_ones[j])
        graph_matrix[i,] <- graph_matrix[i,] - weight * diff_vec
        graph_matrix[j,] <- graph_matrix[j,] + weight * diff_vec
      }
    }
  }
  return(graph_matrix)
}

filter_all_indices <- function(data, col_names, permutation, year, year_skip, index_types){

  # The permutation is transformed into the permutation of years.
  # For example if year = 1990 and year_skip = 5, permu = (0,1,0,1) is mapped to (1990, 1995, 1990, 1995)
  target_years <- year + year_skip * permutation

  # Creates a liost with the names (column = value) to be filtered. For example: list(low_year = 1990, lower_middle_year = 1995, ...)
  filtres <- setNames(as.list(target_years), col_names)

  fila <- reduce(seq_along(filtres), function(d, i) { # seq_along(filtres) = seq(1:lenght(filtres))
    nom_col <- names(filtres)[i]
    valor <- filtres[[i]]
    d |> filter(.data[[nom_col]] == valor)
  }, .init = data)  # reduce(), comença amb el valor entrat a .init i hi aplica l'acomulació de funcions que hi hagis entrat. En aquest cas, acumulem filtres segons la llista filtres i els apliquem a data.
  fila <- fila |> slice(1)

  return(sapply(index_types, function(type) fila[[type]]))

}

get_contributions <- function(data, col_names, graph_matrix, pmatrix, year, index_types, year_skip = 5){

  nr <- nrow(pmatrix)
  nc <- ncol(pmatrix)
  contrafacts_matrix <- apply(pmatrix, 1, filter_all_indices, data = data, col_names = col_names, year = year, year_skip = year_skip, index_types = index_types)
  
  result <- contrafacts_matrix %*% graph_matrix
  rownames(result) <- index_types
  colnames(result) <- col_names

  result_df <- setNames(as.data.frame.table(result), c("Index", "Contribution_group", "Delta")) |> 
    mutate(year = sprintf("%s", year), Delta = Delta /factorial(nc), skip = year_skip) |>
    mutate(Index = factor(Index, levels = index_types), Contribution_group = factor(Contribution_group, levels = col_names))

  return(result_df)
}

bif_discret <- function(mu_i, mu_j, mu, ge_i, ge_j, ge, tot_popu, theta = 0){
  if (theta == 0){
    return(((mu_j - mu_i)/mu + log(mu_i/mu_j) + ge_j/100 - ge_i/100)/tot_popu)
  } else if (theta == 1){
    return(((mu_i - mu_j)*(1+ge)/mu + (mu_j/mu)*(log(mu_j/mu)+ge_j/100) - (mu_i/mu)*(log(mu_i/mu)+ge_i/100))/tot_popu)
  } else if( theta == 2){
    return(((mu_j^2*(1+2*ge_j/100) - mu_i^2*(1+2*ge_i/100)) / mu^2 - 2*(mu_j - mu_i)/mu*(1+2*ge))/tot_popu )
  } else {
    stop("Theta no vàlida")
  }
}

if_discret <- function(ge, ge_global, gdp, gdp_global, tot_popu, theta = 0){
  if (theta == 0){
    return((-ge_global + ((gdp - gdp_global)/gdp_global) + log(gdp_global/gdp) + ge/100)/tot_popu)
  } else if (theta == 1){
    return(((gdp_global-gdp)/gdp_global + gdp/gdp_global*(log(gdp/gdp_global)) - gdp/gdp_global*ge_global)/tot_popu)
  } else if( theta == 2){
    return(((1+ge_global)*(gdp_global-2*gdp)/gdp_global + (1+(ge/100))*(gdp/gdp_global)*(gdp/gdp_global))/tot_popu)
  } else {
    stop("Theta no vàlida")
  }
}
