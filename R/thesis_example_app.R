thesis_example_app <- function() {

   # loading dummy data and preparation
   ae_data <- pharmaverseadam::adae |> dplyr::filter(AEREL %in% c("PROBABLE"))
   dm <- pharmaversesdtm::dm
   dm_2 <- dm |> dplyr::select(-ARMCD)

   # removing variable ARMCD in the second dummy trial and renaming AEOUT to AEOUTCOME
   ae_data_2 <- ae_data |> dplyr::select(-ARMCD) |> # can be used to demonstrate the automatic update of selections and the informative pop up message (Figure 3.6)
                           dplyr::rename(AEOUTCOME = AEOUT) # can be used to produce an error and to demonstrate the tryCatch and App Creator returned message

   #ae_data_2 <- ae_data_2 |> dplyr::select(-SITEID, -RACE) # comment this out and switch to dummy_2 study to demonstrate the behavior if an App Creator UI loses all available choices (Figure 3.8)


   data_list <- list("dummy" = list("ae_data" = ae_data, "dm" = dm),
                     "dummy_2" = list("ae_data" = ae_data_2, "dm" = dm_2))


   # , multiple_sel_example = c("F", "M") # add this to the plot function to demonstrate the behavior when manually deselecting all choices from a multiple selection input (Figure 3.9). The value itself is not used in the plot function
   create_bar_chart <- function(ae_data = ae_data, x_var = "ARMCD", fill_var = "ASEV", faceting = FALSE, ordering = "Default order") {
      # to demonstrate the message displayed in the thesis in Figure 3.7, the filter can be used to filter out all rows from the dataset ae_data.
      # e.g. deselecting all categories in ASEV

      # to demonstrate tryCatch and more informative error feedback by the App Creator. (need to switch to dummy_2 where AEOUT is not present)
      # if (!"AEOUT" %in% colnames(ae_data)) { # comment this out (and the filtering step below) to demonstrate more informative error feedback (Figure 3.11)
      #    return("Not able to create the plot for the selected study, because AEOUT is not a present variable.")
      # }
      # ae_data <- ae_data |> dplyr::filter(AEOUT == "NOT RECOVERED/NOT RESOLVED") # comment this out without the if block above to demonstrate tryCatch (Figure 3.10)

      # permit faceting while using descending or ascending order: (Figure 3.14)
      if (faceting && ordering != "Default order") {
         return("Ordering not working while faceting is active. Please disable faceting or select default ordering.")
      }

      if (ordering != "Default order") {
         counts <- table(ae_data[[x_var]])
         if (ordering == "Ascending") levels_ordered <- names(sort(counts))
         else levels_ordered <- names(sort(counts, decreasing = TRUE))
         ae_data[[x_var]] <- factor(ae_data[[x_var]], levels = levels_ordered)
      }

      #ae_data <- ae_data |> dplyr::slice_head(n = 0) # example for no rows in the plot. (Figure 3.15)

      plot <- ggplot2::ggplot(ae_data, aes(x = .data[[x_var]])) +
         geom_bar(aes(fill = .data[[fill_var]])) +
         labs(y = "Number of drug-related adverse events (AEs)") +
         theme_minimal()

      if (faceting) plot <- plot + ggplot2::facet_wrap(vars(.data[[fill_var]]),
                                                       scales = "free",
                                                       ncol = 2)

      return(plot)
   }




   # Module call
   plots <- mod_plots(module_id = "plots",
                      subjid_var = "USUBJID",
                      plot_function = create_bar_chart,
                      ui_args = list(
                         x_var = list(label = "Select variable for the x-axis: ", limit_to = c("SITEID", "RACE", "ARMCD")),
                         fill_var = list(label = "Select variable for grouping:", limit_to = c("ASEV", "AEBODSYS", "AEOUT")),
                         faceting = list(label =  "Display groups in separate panels"),
                         ordering = list(label = "Select mode for ordering the bars:", choices = c("Default order", "Ascending", "Descending"))
                      ),
                      receiver_id = "papo",
                      dataset_names = c("ae_data"))


   papo <- dv.papo::mod_patient_profile(module_id = "papo",
                                        subject_level_dataset_name = "dm",
                                        subjid_var = "USUBJID",
                                        summary = list(
                                           vars = c("USUBJID", "SITEID", "ARMCD", "AGE", "RACE", "SEX"),
                                           column_count = 3L
                                        ),
                                        sender_ids = "plots")


   # Launching the DaVinci app
   dv.manager::run_app(
      data = data_list,
      module_list = list("Plots" = plots, "Papo" = papo),
      filter_dataset_name  = "dm",
      filter_key = "USUBJID"
   )
}
