cqm_boxplot_clean <- function() {

   # loading dummy data and preparation
   dm <-  pharmaverseadam::adsl
   vs <- pharmaversesdtm::vs
   adae <- pharmaverseadam::adae |> dplyr::mutate(AESER = ifelse("N", FALSE, TRUE)) # for dv.papo


   data_list <- list("dummy" = list("dm" = dm, "vs" = vs, "adae" = adae))


   create_boxplot <- function(vs = vs, dm = dm, vital_signs = c("Diastolic Blood Pressure", "Pulse Rate", "Systolic Blood Pressure"), faceting = FALSE)  {

      vs$VISITNUM <- as.factor(vs$VISITNUM)
      attr(vs$VISITNUM, "label") <- "Visit Number"
      plot_data <- vs |> dplyr::filter(VSTEST %in% vital_signs)
      if (nrow(plot_data) == 0) return("No rows available.")

      plot <- ggplot2::ggplot(plot_data, aes(x = VISITNUM, y = VSSTRESN, fill = VSTEST, color = VSTEST)) +
         ggplot2::geom_boxplot(alpha = 0.5) +
         ggplot2::theme_minimal()

      if (faceting) plot <- plot + facet_wrap(vars(VSTEST), ncol = 2, scales = "free_y")

      return(plot)
   }




   # Module call
   plots <- mod_plots(module_id = "cqm_boxplot",
                      plot_function = create_boxplot,
                      ui_args = list(vital_signs = list(label = "Vital signs to include in the plot:", limit_to = c("Diastolic Blood Pressure", "Pulse Rate",  "Systolic Blood Pressure"))
                                     ),
                      dataset_names = c("dm", "vs")
                      ,receiver_id = "papo"
                      )


   papo <- dv.papo::mod_patient_profile(module_id = "papo",
                                        subject_level_dataset_name = "dm",
                                        subjid_var = "USUBJID",
                                        summary = list(
                                           vars = c("USUBJID", "SITEID", "ARM", "AGE", "RACE", "SEX"),
                                           column_count = 3L
                                        ),
                                        plots = list(
                                           timeline_info = c(trt_start_date = "TRTSDT", trt_end_date = "TRTEDT"),
                                           range_plots = list(
                                              "Adverse Events" = list(
                                                 dataset = "adae",
                                                 vars = c(
                                                    start_date = "ASTDT", end_date = "AENDT",
                                                    decode = "AEDECOD", grading = "AESEV", serious_ae = "AESER"
                                                 ),
                                                 tooltip = c("AE Start Day: " = "AESTDY", "AE End Day: " = "AENDY")
                                              )
                                           ),
                                           value_plots = list()
                                        ),
                                        sender_ids = "cqm_boxplot")


   # Launching the DaVinci app
   dv.manager::run_app(
      data = data_list,
      module_list = list("Plots" = plots, "Papo" = papo),
      filter_data = "dm",
      filter_key = "USUBJID"
   )
}
