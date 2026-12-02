# This file contains some data managment utilities.

# The following function aims to import and prepare population data from the UN World Population Prospects database.
# Convert population figures to individuals and calculate each country's share of the global population.
get_population_data <- function(data_file_path, trg_years = seq(from = 1990, to = 2022, by = 1)){

   # Read the data, only retaining the desired years, simplify the name of some columns and convert population thousends to units.
  population_data <- read_xlsx(path = data_file_path, skip = 16, col_types = "text") |>
    filter(Year %in% trg_years & Type == "Country/Area") |>
    select(`Total Population, as of 1 July (thousands)`, Year, `ISO3 Alpha-code`) |>
    rename(population = `Total Population, as of 1 July (thousands)`, year = Year, c3 = `ISO3 Alpha-code`) |>
    mutate(population = as.numeric(population) * 1000, year = as.numeric(year)) |>
    # Calculate each country's share of the total population in each year.
    group_by(year) |> mutate(population_share = population / sum(population)) |> ungroup()

  return(population_data)
}

# The next function aims to import and prepare country-level income data from the WIID Global database.
# Retain complete observations for the selected years and other specified filters.
get_income_data <- function(data_file_path, filters = list(year = seq(from = 1990, to = 2022, by = 1))) {

  # Convert the filtering criteria into expressions for dplyr::filter().
  filter_conditions <- purrr::imap(
    filters,
    ~ rlang::call2("%in%", rlang::sym(.y), .x)
  ) |> unname()

  # Read the data filter NA values in ge0, ge1, ge2, gdp and population columns
  income_data <- read_xlsx(path = data_file_path, col_types = "text") |>
    filter(
      area == "Country",
      !if_any(c(ge0, ge1, ge2, gdp, population), is.na),
      !!!filter_conditions
    ) |>
    select(area, country, c3, incomegroup, year, ge0, ge1, ge2, gdp) |>
    # Convert numerical variables from character to numeric format.
    mutate(gdp = as.numeric(gdp), ge0 = as.numeric(ge0), ge1 = as.numeric(ge1), ge2 = as.numeric(ge2), year = as.numeric(year))

  return(income_data)
}


# Import bilateral migration data and standardise the names of the main variables.
get_migration_data <- function(data_file_path){

  migration_table <- read.csv(data_file_path) |>
    rename(year = Year, c3_orig = Origin.ISO, c3_dest = Destination.ISO) |>
    # Remove the auxiliary index column.
    select(-X)

  return(migration_table)
}


# Export a data frame to an Excel worksheet.
# Create a workbook if necessary, or overwrite/append data to an existing worksheet.
save_to_excel <- function(data, sheet, excel_path, overwritte = TRUE) {

  # Check whether the output file and directory already exist.
  file_exists <- file.exists(excel_path)
  output_dir <- dirname(excel_path)

  if (!dir.exists(output_dir)) {
    dir.create(output_dir, recursive = TRUE)
  }

  if (file_exists) {
    wb <- loadWorkbook(excel_path)
    sheet_exists <- sheet %in% names(wb)

    if (sheet_exists) {
      if (overwritte) {
        # Replace the contents of the existing worksheet.
        removeWorksheet(wb, sheet)
        addWorksheet(wb, sheet)
        writeData(wb, sheet = sheet, x = data, colNames = TRUE)
      } else {
        # Append new observations and remove exact duplicate rows.
        existing_data <- read.xlsx(excel_path, sheet = sheet)
        combined_data <- bind_rows(existing_data, data) |> distinct()
        removeWorksheet(wb, sheet)
        addWorksheet(wb, sheet)
        writeData(wb, sheet = sheet, x = combined_data, colNames = TRUE)
      }
    } else {
      # Add a new worksheet to the existing workbook.
      addWorksheet(wb, sheet)
      writeData(wb, sheet = sheet, x = data, colNames = TRUE)
    }

    saveWorkbook(wb, excel_path, overwrite = TRUE)

  } else {
    # Create a new workbook and save the data in the requested worksheet.
    write.xlsx(data, file = excel_path, sheetName = sheet, colNames = TRUE, create.dir = TRUE)
  }
}