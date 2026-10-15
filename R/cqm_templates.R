cqm_scatter_template <- function(datasets) {
   vs <- datasets$vs
   dm <- datasets$dm
   checkmate::assert("SEX" %in% names(dm))
   # ...



   plot_function <- function(vs = vs, dm = dm, levels = c("F","M"), visit_number = "1.0", one_row = FALSE)  {

      # Plot specific data preparation
      vs_visits <- vs |> dplyr::filter(VISITNUM == as.numeric(visit_number))

      vs_filtered <- vs_visits |> dplyr::filter(VSTESTCD %in% c("HEIGHT", "WEIGHT"))
      if (nrow(vs_filtered) == 0) return("No rows available")
      if (!("HEIGHT" %in% unique(vs_filtered$VSTESTCD) && "WEIGHT" %in% unique(vs_filtered$VSTESTCD))) return("No rows available")


      vs_wide <- vs_filtered |> dplyr::select(all_of(c("USUBJID", "VISIT", "VSTESTCD", "VSSTRESN"))) |>
         tidyr::pivot_wider(names_from = VSTESTCD, values_from = VSSTRESN)

      vs_wide_complete <- vs_wide |> filter(!is.na(.data[["HEIGHT"]]) & !is.na(.data[["WEIGHT"]]))
      df <- vs_wide_complete |> dplyr::left_join(dm |> select(USUBJID, SEX), by = "USUBJID")
      df_filtered <- df |> dplyr::filter(SEX %in% levels)
      if (nrow(df_filtered) == 0) return("No rows available.")


      # Plot Creation
      if (one_row) df_filtered <- df_filtered |> dplyr::slice_head(n = 1)

      plot <- ggplot2::ggplot(df_filtered, aes(x = HEIGHT, y = WEIGHT, color = SEX)) +
         ggplot2::geom_point() +
         ggplot2::theme(axis.text.x = ggplot2::element_text(size = 20), axis.title.x = element_text(size = 20)) +
         theme_minimal()
      return(plot)
   }
   return(plot_function)
}


