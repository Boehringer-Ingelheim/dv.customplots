dm <- data.frame(
  USUBJID = c("S1", "S2", "S3", "S4"),
  ARM = c("A", "A", "B", "B"),
  SEX = factor(c("F", "M", "F", "M")),
  AGE = c(30, 40, 50, 60),
  WEIGHT = c(70, 80, 90, 100)
)

plot_function <- function(dm = NULL, y_var = "AGE", sex_levels = c("F", "M")) {
  plot_data <- dm |> dplyr::filter(.data$SEX %in% sex_levels)
  ggplot2::ggplot(plot_data, ggplot2::aes(x = .data$ARM, y = .data[[y_var]])) +
    ggplot2::geom_col()
}

dv.manager::run_app(
  data = list(
    "Demo" = list(dm = dm),
    "Demo 2" = list(dm = dm[dm$SEX == "F", ])
  ),
  module_list = list(
    "Plots" = dv.customplots::mod_plots(
      module_id = "mod",
      plot_function = plot_function,
      dataset_names = "dm"
    )
  ),
  filter_dataset_name = "dm",
  filter_key = "USUBJID"
)
