cqm_scatter_clean <- function() {
   library(tidyr)


   # loading dummy data and preparation
   dm <- pharmaversesdtm::dm
   vs <- pharmaversesdtm::vs

   dm_2 <- dm |> dplyr::select(-SEX)


   data_list <- list("dummy" = list("vs" = vs, "dm" = dm),
                     "dummy_2" = list("vs" = vs, "dm" = dm_2))








    create_scatter_plot <- function(vs = vs, dm = dm, levels = c("F","M"))  {
      filtered_subjects <- dm |>
         filter(SEX %in% levels) |>
         select(USUBJID, SEX, ARM)

      plot_data <- vs |>
         filter(VSTESTCD %in% c("HEIGHT", "WEIGHT")) |>
         select(USUBJID, VISIT, VSTESTCD, VSSTRESN) |>
         pivot_wider(names_from = VSTESTCD, values_from = VSSTRESN) |>
         drop_na(HEIGHT, WEIGHT) |>
         inner_join(filtered_subjects, by = "USUBJID")


      plot <- ggplot(plot_data, aes(x = HEIGHT, y = WEIGHT, color = SEX)) +
         geom_point() +
         theme_minimal() #+
         #geom_smooth()

      return(plot)
   }


   # Module call
   plots <- mod_plots(module_id = "cqm_scatter",
                      plot_function = create_scatter_plot,
                      ui_args = list(levels = list(label = "Select SEX to include: ")),
                      dataset_names = c("dm", "vs")
                      #, receiver_id = "papo"
                      )


   # papo <- dv.papo::mod_patient_profile(module_id = "papo",
   #                                      subject_level_dataset_name = "dm",
   #                                      subjid_var = "USUBJID",
   #                                      summary = list(
   #                                         vars = c("USUBJID", "SITEID", "ARM", "AGE", "RACE", "SEX"),
   #                                         column_count = 3L
   #                                      ),
   #                                      sender_ids = "cqm_scatter")


   # Launching the DaVinci app
   dv.manager::run_app(
      data = data_list,
      module_list = list("Plots" = plots), #, "Papo" = papo
      filter_data = "dm",
      filter_key = "USUBJID"
   )
}
