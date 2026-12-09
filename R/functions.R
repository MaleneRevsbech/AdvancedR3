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
    )) |>
    dplyr::mutate(dplyr::across(tidyselect::where(is.numeric), ~ round(., 2))) |>
    dplyr::rename_with(.cols = dplyr::everything(), ~ stringr::str_replace_all(., pattern = "value_", replacement = "")) |>
    dplyr::rename_with(.cols = dplyr::everything(), ~ toupper(.)) |>
    dplyr::mutate(MeanSD = glue::glue("{MEAN} ({SD})")) |>
    dplyr::select(-MEAN, -SD)
}
