cqm_bar_chart_clean <- function() {

   # loading dummy data and preparation
   dm <- pharmaversesdtm::dm

   ae <- pharmaversesdtm::ae |> dplyr::mutate(
         AECAUS = dplyr::if_else(AEREL == "PROBABLE", "Y", "N")
      )


   data_list <- list("dummy" = list("dm" = dm, "ae" = ae),
                     "dummy_2" = list("dm" = dm, "ae" = ae))




   create_bar_chart <- function(dm = dm, ae = ae,
                                group_var = "SEX",
                                facet_var = "ETHNIC",
                                total_count = TRUE
                                )
      {
      ae <- ae |> dplyr::filter(AECAUS == "Y")
      plot_data <- dm |>
         dplyr::mutate(ae_occurred = if_else(USUBJID %in% ae$USUBJID, "Y", "N")) |>
         dplyr::filter(ae_occurred == "Y")


      plot <- ggplot2::ggplot(plot_data, aes(x = SITEID)) +
         geom_bar(aes(fill = .data[[group_var]])) +
         ggplot2::facet_wrap(vars(.data[[facet_var]]), scales = "free", ncol = 2) +
         theme_minimal() +
         labs(y = "Number of Patients with drug-related AEs")

      if (total_count) {
         plot <- plot + geom_text(aes(label = after_stat(count)),
                                  stat = "count",
                                  vjust = -0.1,
                                  size = 2.5)
      }
      return(plot)
   }


   # statische Ausführung
   create_bar_chart(dm = dm, ae = ae, group_var = "SEX", facet_var = "ETHNIC", total_count = FALSE)




   # Module call
   plots <- mod_plots(module_id = "plots",
                      plot_function = create_bar_chart,
                      subjid_var = "USUBJID",
                      ui_args = list(
                         facet_var = list(label =  "Display separate panels by:", limit_to = c("ETHNIC", "RACE")),
                         group_var = list(label = "Select group: ", limit_to = c("SEX", "ARM")),
                         total_count = list(label = "Show total bar count")
                      ),
                      dataset_names = c("dm", "ae"))




   # Launching the DaVinci app
   dv.manager::run_app(
      data = data_list,
      module_list = list("Plots" = plots),
      filter_data = "dm",
      filter_key = "USUBJID"
   )
}
