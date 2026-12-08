




#' create table descriptive stats
#'
#' @param data
#'
#' @returns a table with descriptive stats, including mean and ad for numeric values
create_table_descriptive_stats <- function(data) {
  data |>
    dplyr::select(where(is.numeric)) |>
    tidyr::pivot_longer(everything()) |>
    dplyr::group_by(name) |>
    dplyr::summarise(across(value, list(mean = mean, sd = sd)))
}
