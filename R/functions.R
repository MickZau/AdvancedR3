#' Calculate descriptive statistics of each variable.
#'
#' @param data The CV risk dataset.
#'
#' @return A data.frame/tibble.
#'
create_table_descriptive_stats <- function(data) {
  data |>
    dplyr::select(tidyselect::where(is.numeric)) |>
    tidyr::pivot_longer(tidyselect::everything()) |>
    dplyr::group_by(name) |>
    dplyr::summarise(dplyr::across(value, list(mean = mean, sd = sd)))
}

#' Basic bar plot
#'
#' @param data
#'
#' @returns “A plot object.”
create_plot_counts <- function(data) {
  data |>
    dplyr::select(
      tidyselect::where(is.logical)
    ) |>
    tidyr::pivot_longer(
      targets::everything()
    ) |>
    dplyr::mutate(
      name = snakecase::to_sentence_case(name)
    ) |>
    ggplot2::ggplot(ggplot2::aes(x = value, fill = value)) +
    ggplot2::geom_bar() +
    ggplot2::facet_wrap(ggplot2::vars(name)) +
    ggplot2::theme(legend.position = NULL) +
    ggplot2::theme_classic()
}
