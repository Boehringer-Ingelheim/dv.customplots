mock_plotly_plot <- function() {

   # # loading dummy data and preparation
   dm <- pharmaversesdtm::dm

   data_list <- list("dummy" = list("dm" = dm))


   create_bar_chart <- function(dm = dm, x_var = "SEX", switch_to_ggplot = FALSE, no_rows_in_plot = FALSE) {
      df <- dm |>
         dplyr::group_by(.data[[x_var]]) |>
         dplyr::summarise(mean_age = mean(AGE, na.rm = TRUE))

      # Plotly Plot
      if (!switch_to_ggplot) {
         if (no_rows_in_plot) df <- df |> dplyr::filter(.data[["SEX"]] == "x")
         plot <- plotly::plot_ly(
            data = df,
            x = ~.data[[x_var]],
            y = ~mean_age,
            type = "bar"
         ) |>
            plotly::layout(
               title = "Average AGE",
               xaxis = list(title = x_var),
               yaxis = list(title = "Mean Age")
            )
      } else {
         plot <- ggplot2::ggplot(df, aes(x = .data[[x_var]])) + geom_col(aes(y = .data[["mean_age"]]))
      }
      return(plot)

   }


   # Module call
   plots <- mod_plots(module_id = "plotly_barchart",
                      plot_function = create_bar_chart,                                               # anscheinend gibt es für keine anderen Choices Visits. Das aber auch als Limitation benutzen, dass der App Creator sowas selbst gucken muss falls gefiltert wird. Und so spezifische data preparation usw.
                      ui_args = list(),
                      dataset_names = c("dm"))


   # Launching the DaVinci app
   dv.manager::run_app(
      data = data_list,
      module_list = list("Plots" = plots),
      filter_data = "dm",
      filter_key = "USUBJID"
   )
}
