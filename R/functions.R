




#' create table descriptive stats
#'
#' @param data
#'
#' @returns a table with descriptive stats, including mean and ad for numeric values
create_table_descriptive_stats <- function(data) {
  data |>
    dplyr::select(tidyselect::where(is.numeric)) |>
    tidyr::pivot_longer(tidyselect::everything()) |>
    dplyr::group_by(name) |>
    dplyr::summarise(dplyr::across(value, list(mean = mean, sd = sd)))
}






#' create descriptive plots
#'
#' @param data
#'
#' @returns plots with TRUE/FALSE informaiton
create_plot_counts <- function(data) {
  data |>
    dplyr::select(where(is.logical)) |>
    tidyr::pivot_longer(everything()) |>
    ggplot2::ggplot(aes(x = value)) +
    ggplot2::geom_bar() +
    ggplot2::facet_wrap(vars(name))
}
