library(dplyr)
library(readxl)
library(openxlsx)
library(purrr)
library(rlang)

get_population_data <- function(data_file_path, trg_years = seq(from = 1990, to = 2022, by = 1)){
  
  population_data <- read_xlsx(path = data_file_path, skip = 16, col_types = "text") |>
    filter(Year %in% trg_years & Type == "Country/Area") |>
    select(`Total Population, as of 1 July (thousands)`, Year, `ISO3 Alpha-code`) |>
    rename(population = `Total Population, as of 1 July (thousands)`, year = Year, c3 = `ISO3 Alpha-code`) |>
    mutate(population = as.numeric(population) * 1000, year = as.numeric(year)) |>
    group_by(year) |> mutate(population_share = population / sum(population)) |> ungroup()

  return(population_data)
}

get_income_data <- function(data_file_path, filters = list(year = seq(from = 1990, to = 2022, by = 1)) ) {
  
  filter_conditions <- purrr::imap(
    filters,
    ~ rlang::call2("%in%", rlang::sym(.y), .x)
  )|> unname()

  income_data <- read_xlsx(path = data_file_path, col_types = "text") |>
    filter( area == "Country" ,
      !if_any(c(gini, ge0, ge1, ge2, gdp, population), is.na),
      !!!filter_conditions ) |>
    select( area, country, c3, incomegroup, year, ge0, ge1, ge2, gdp) |>
    mutate(gdp = as.numeric(gdp), ge0 = as.numeric(ge0), ge1 = as.numeric(ge1), ge2 = as.numeric(ge2), year = as.numeric(year))

  return(income_data)

}

get_migration_data <- function(data_file_path){

  migration_table <- read.csv(data_file_path) |>
    rename(year = Year, c3_orig = Origin.ISO, c3_dest = Destination.ISO) |>
    select(-X)

  return(migration_table)

}

save_to_excel <- function(data, sheet, excel_path, overwritte = TRUE) {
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
        # Overwrite existing sheet contents
        removeWorksheet(wb, sheet)
        addWorksheet(wb, sheet)
        writeData(wb, sheet = sheet, x = data, colNames = TRUE)
      } else {
        # Append data to existing sheet
        existing_data <- read.xlsx(excel_path, sheet = sheet)
        combined_data <- bind_rows(existing_data, data) |> distinct()
        removeWorksheet(wb, sheet)
        addWorksheet(wb, sheet)
        writeData(wb, sheet = sheet, x = combined_data, colNames = TRUE)
      }
    } else {
      # Create new sheet
      addWorksheet(wb, sheet)
      writeData(wb, sheet = sheet, x = data, colNames = TRUE)
    }
    saveWorkbook(wb, excel_path, overwrite = TRUE)
  } else {
    # Create new Excel file
    write.xlsx( data, file = excel_path, sheetName = sheet, colNames = TRUE, create.dir = TRUE
    )
  }
}