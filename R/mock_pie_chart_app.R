mock_pie_chart <- function() {

   # # loading dummy data and preparation
   # # loading dummy data and preparation
   dm <- pharmaversesdtm::dm
   adae <- pharmaverseadam::adae |> dplyr::filter(EOSSTT == "DISCONTINUED")


   dm_2 <- pharmaversesdtm::dm |>
      dplyr::select(-.data[["SITEID"]]) |> # SITEID not in second dm
      dplyr::filter(.data[["RACE"]] %in% c("AMERICAN INDIAN OR ALASKA NATIVE", "WHITE")) # less levels in RACE
   adae_2 <- adae


   data_list <- list("dummy" = list("dm" = dm
                                    , "adae" = adae
   ),
   "dummy_2" = list("dm" = dm_2,
                    "adae" = adae_2))



   create_pie_chart <- function(dm = dm, adae = adae, group_col = "AEDECOD", filter_var = "NOT RECOVERED/NOT RESOLVED", type = "with geom_col") {

      ae_flagged <- adae |> dplyr::mutate(disc = ifelse(AEACN == "DRUG WITHDRAWN", TRUE, FALSE))
      #View(ae_flagged)
      print(group_col %in% names(ae_flagged))# A) AEs, die zu Discontinuation geführt haben
      disc_tbl <- ae_flagged |>
         dplyr::filter(disc) |>
         dplyr::count(.data[[group_col]], name = "n") |>
         dplyr::rename_with(~"reason", dplyr::all_of(group_col))

      # B) Eine Sammelzeile für alle ohne Discontinuation
      nodisc_tbl <- ae_flagged |>
         dplyr::filter(!isTRUE(disc)) |>
         dplyr::summarise(reason = "Not leading to discontinuation", n = dplyr::n())

      # C) Zusammenführen + Prozent
      result <- dplyr::bind_rows(disc_tbl, nodisc_tbl) |>
         dplyr::mutate(pct = n / sum(n))


      if (type == "with geom_col") {
         col_layer <- geom_col(width = 1, aes(x = "", y = pct, fill = reason))

      } else {
         col_layer <- geom_bar(width = 1, data = pharmaverseadam::adae, mapping = aes(x = factor(1), fill = RACE))
      }

      plt <- ggplot(result) +
         col_layer +
         coord_polar(theta = "y", direction = 1) + theme_void()

      plt

   }




   # Module call
   plots <- mod_plots(module_id = "pie_chart",
                      plot_function = create_pie_chart,
                      ui_args = list(group_col = list(label = "Choose grouping column:", limit_to = c("AEDECOD", "AEHLGT", "AEHLT", "AESOC", "AELLT")),
                                     filter_var = list(label = "Which adverse events should be included=  ", limit_to = c("NOT RECOVERED/NOT RESOLVED", "FATAL")),
                                     type = list("Choose type: ", choices = c("with geom_col", "with geom_bar"))),
                      dataset_names = c("dm", "adae"),
                      #data_checks_function = NULL
                      )


   # Launching the DaVinci app
   dv.manager::run_app(
      data = data_list,
      module_list = list("Plots" = plots),
      filter_data = "dm",
      filter_key = "USUBJID"
   )
}
