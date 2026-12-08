#' Function to calculate summary statistics for a table and also making it long format
#'
#' @param data a data frame with cv data
#'
#' @returns a dataframe with mean and sd of the data
#'
create_table_statistics_stats <- function(data) {
  data |>
    dplyr::select(tidyselect::where(is.numeric)) |>
    tidyr::pivot_longer(cols = tidyselect::everything()) |>
    dplyr::group_by(name) |>
    dplyr::summarise(dplyr::across(
      value,
      list(
        mean = mean,
        sd = sd
      )
    ))
}
