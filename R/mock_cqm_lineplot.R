mock_cqm_lineplot <- function() {

   # # loading dummy data and preparation
   dm <- pharmaversesdtm::dm
   vs <- pharmaversesdtm::vs


   dm_2 <- dm #|> dplyr::mutate()
   vs_2 <- vs


   data_list <- list("dummy" = list("vs" = vs, "dm" = dm),
                     "dummy_2" = list("vs" = vs_2, "dm" = dm_2))



   create_lineplot <- function(vs = vs, dm = dm, vital_signs = c("Diastolic Blood Pressure", "Pulse Rate",  "Systolic Blood Pressure"))  {

      # Plot specific data preparation

      vs_filtered <- vs |> dplyr::filter(VSTEST %in% vital_signs)
      if (nrow(vs_filtered) == 0) return("No rows")

      vs_means <- vs_filtered |> dplyr::group_by(VISITNUM, VSTEST) |>
                                 dplyr::summarise(mean_vsstresn = mean(VSSTRESN, na.rm = TRUE),
                                                  .groups = "drop")


      plot <- ggplot2::ggplot(vs_means, aes(x = VISITNUM, y = mean_vsstresn, color = VSTEST)) +
         ggplot2::geom_line() + geom_point()
         ggplot2::theme_minimal()


      return(plot)
   }




   # Module call
   plots <- mod_plots(module_id = "cqm_scatter",
                      plot_function = create_lineplot,
                      ui_args = list(vital_signs = list(label = "Vital signs to include in the plot:", limit_to = c("Diastolic Blood Pressure", "Pulse Rate",  "Systolic Blood Pressure"))),
                      dataset_names = c("dm", "vs"))


   # Launching the DaVinci app
   dv.manager::run_app(
      data = data_list,
      module_list = list("Plots" = plots),
      filter_data = "dm",
      filter_key = "USUBJID"
   )
}
