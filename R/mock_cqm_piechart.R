
mock_cqm_piechart <- function() {

   # # loading dummy data and preparation
   dm <- pharmaversesdtm::dm
   ae <- pharmaversesdtm::ae

   data_list <- list("dummy" = list("dm" = dm, "ae" = ae))


   create_pie_chart <- function(ae = ae, type = "Patients with serious AEs") {

      if (type == "Patients with serious AEs") {
         filtered_ae <- ae |> filter(AESER == "Y")
         title_var <- "Patients with Serious Adverse Events"
      } else {
         filtered_ae <- ae |> filter(AEOUT == "NOT RECOVERED/NOT RESOLVED")
         title_var <- "Patients with Unresolved or not Recovered Adverse Events"
      }

      plot_data <- filtered_ae |>
         distinct(USUBJID, AESOC) |>
         count(AESOC, name = "n_patients")

      plot <- ggplot(plot_data, aes(x = "", n_patients, fill = AESOC)) +
         geom_col(width = 1) +
         coord_polar(theta = "y") +
         theme_void() +
         labs(title = title_var)

      return(plot)
}



   # Module call
   plots <- mod_plots(module_id = "pie_chart",
                      plot_function = create_pie_chart,
                      ui_args = list(type = list("Choose plot type: ", choices = c("Patients with unresolved AEs", "Patients with serious AEs"))),
                      dataset_names = c("ae"))


   # Launching the DaVinci app
   dv.manager::run_app(
      data = data_list,
      module_list = list("Plots" = plots),
      filter_data = "dm",
      filter_key = "USUBJID"
   )
}
