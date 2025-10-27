# ==============================================================================
# Utility Functions for Code Refactoring
# ==============================================================================
#' Filter data by focus years with validation
#' @param data Data frame with year_published column
#' @param years Years to filter (default: 2022-2023)
#' @return Filtered data frame
filter_focus_years <- function(data, years = c(2022, 2023)) {
  data |>
    dplyr::filter(year_published %in% years) |>
    dplyr::mutate(year_published = as.integer(year_published))
}

#' Create file output with directory creation
#' @param data Data to write
#' @param file_path Output file path
#' @param write_function Function to use for writing (default: readr::write_csv)
#' @return File path
create_file_output <- function(
  data,
  file_path,
  write_function = readr::write_csv
) {
  # Ensure directory exists
  fs::dir_create(dirname(file_path))

  # Write data
  write_function(data, file_path)

  file_path
}
