#' A function to round numeric columns
#'
#' @param data the tibble
#' @param digits the number of digits to round to
#'
#' @returns a tibble
round_numeric_columns <- function(data, digits) {
  data |>
    dplyr::mutate(dplyr::across(
      tidyselect::where(is.numeric), \(x) round(x, digits)
    ))
}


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
    round_numeric_columns(2) |>
    # dplyr::mutate(dplyr::across(tidyselect::where(is.numeric), ~ round(., 2))) |>
    dplyr::rename_with(.cols = dplyr::everything(), ~ stringr::str_replace_all(., pattern = "value_", replacement = "")) |>
    dplyr::rename_with(.cols = dplyr::everything(), ~ toupper(.)) |>
    dplyr::mutate(MeanSD = glue::glue("{MEAN} ({SD})")) |>
    dplyr::select(-MEAN, -SD)
}

#' function to create a plot of the data
#'
#' @param data data with CV risk factors
#'
#' @returns a plot object
create_plots_count <- function(data) {
  data |>
    dplyr::select(tidyselect::where(is.logical)) |>
    tidyr::pivot_longer(cols = tidyr::everything()) |>
    dplyr::mutate(name = snakecase::to_sentence_case(name)) |>
    ggplot2::ggplot(ggplot2::aes(x = value, fill = value)) +
    ggplot2::geom_bar() +
    ggplot2::facet_wrap(ggplot2::vars(name)) +
    ggplot2::theme_classic() +
    ggplot2::labs(x = "Answer", y = "Number") +
    ggplot2::scale_fill_manual(values = c("red", "purple"))
}

#' A function to fit a glm model and print the results nicely
#'
#' @param data a data frame
#' @param model he model formula
#'
#' @returns a model object
fit_model <- function(data, model) {
  data |>
    dplyr::select(all.vars(model)) |>
    dplyr::mutate(
      dplyr::across(dplyr::where(is.numeric), \(x) as.vector(scale(x)))
    ) |>
    stats::glm(
      formula = model,
      family = stats::binomial(link = logit)
    ) |>
    broom::tidy(exponentiate = TRUE) |>
    dplyr::mutate(
      model = deparse(model, width.cutoff = 200), .before = dplyr::everything()
    )
}

#' Function to run multiple models given a list of formulas
#'
#' @param data a data frame
#'
#' @returns a tibble with all model results
fit_all_models <- function(data) {
  list(
    outcome_death ~ score2_10y,
    outcome_death ~ ascvd_pce_10y,
    outcome_any_cv_event ~ score2_10y,
    outcome_any_cv_event ~ ascvd_pce_10y,
    outcome_death ~ score2_10y + age + gender + smoking + alcohol_use,
    outcome_death ~ ascvd_pce_10y + age + gender + smoking + alcohol_use,
    outcome_any_cv_event ~ score2_10y + age + gender + smoking + alcohol_use,
    outcome_any_cv_event ~ ascvd_pce_10y + age + gender + smoking + alcohol_use
  ) |>
    purrr::map(\(model) fit_model(data, model)) |>
    purrr::list_rbind() |>
    dplyr::mutate(
      outcome = stringr::word(model, 1),
      predictor = stringr::word(model, 3),
      .before = tidyselect::everything()
    ) |>
    round_numeric_columns(2)
}


#' Function to modift data and generate a whiskers plot (forest plot) of model results
#'
#' @param results logistic model results
#'
#' @returns a ggplot with whiskers
create_plot_model_results <- function(results) {
  ggplot_res <- results |>
    dplyr::filter(stringr::str_detect(term, predictor)) |>
    dplyr::mutate(model = dplyr::case_when(
      stringr::str_count(model, "\\w+") > 3 ~ "Adjusted", # if more than 3 words, its the adjusted model
      .default = "Unadjusted"
    )) |>
    ggplot2::ggplot(ggplot2::aes(
      y = predictor,
      x = estimate,
      xmin = estimate - std.error,
      xmax = estimate + std.error,
      colour = model
    )) +
    ggplot2::geom_pointrange(position = ggplot2::position_dodge(
      width = 0.2
    )) +
    ggplot2::geom_vline(xintercept = 1, linetype = "dashed") +
    ggplot2::facet_grid(cols = dplyr::vars(outcome)) +
    ggplot2::theme_minimal() +
    ggplot2::labs(x = "Odds Ratio", y = "Predictor") +
    ggplot2::scale_color_viridis_d()

  return(ggplot_res)
}
