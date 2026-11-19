mock_cqm_lineplot <- function() {

  # loading dummy data and preparation
  dm <- pharmaversesdtm::dm
  vs <- pharmaversesdtm::vs

  dm_2 <- dm #|> dplyr::mutate()
  vs_2 <- vs

  data_list <- list("dummy" = list("vs" = vs, "dm" = dm),
                    "dummy_2" = list("vs" = vs_2, "dm" = dm_2))

    included_vital_signs <- c(
    "Diastolic Blood Pressure",
    "Pulse Rate",
    "Systolic Blood Pressure"
  )

  create_lineplot <- function(vs = vs,
                              dm = dm,
                              vital_signs =  c(
                                "Diastolic Blood Pressure",
                                "Pulse Rate",
                                "Systolic Blood Pressure"
                                )
                              )  {

    # Plot specific data preparation
    vs_filtered <- vs |> dplyr::filter(.data$VSTEST %in% vital_signs)
    if (nrow(vs_filtered) == 0) return("No data available")

    vs_means <- vs_filtered |>
      dplyr::group_by(.data$VISITNUM, .data$VSTEST) |>
      dplyr::summarise(mean_vsstresn = mean(.data$VSSTRESN, na.rm = TRUE),
                       .groups = "drop")

    plot <- ggplot2::ggplot(vs_means,
                            ggplot2::aes(
                              x = .data$VISITNUM,
                              y = .data$mean_vsstresn,
                              color = .data$VSTEST)
                            ) +
      ggplot2::geom_line() +
      ggplot2::geom_point() +
      ggplot2::theme_minimal()
    return(plot)
  }

  # Module call
  plots <- mod_plots(module_id = "cqm_lineplot",
                     plot_function = create_lineplot,
                     ui_args = list(vital_signs = list(label = "Vital signs to include in the plot:",
                                                       limit_to = included_vital_signs)),
                     dataset_names = c("dm", "vs"))

  # Launching the DaVinci app
  dv.manager::run_app(
    data = data_list,
    module_list = list("Plots" = plots),
    filter_dataset_name = "dm",
    filter_key = "USUBJID"
  )
}



mock_cqm_piechart <- function() {

  # # loading dummy data and preparation
  dm <- pharmaversesdtm::dm
  ae <- pharmaversesdtm::ae

  data_list <- list("dummy" = list("dm" = dm, "ae" = ae))


  create_pie_chart <- function(ae = ae, type = "Patients with serious AEs") {

    if (type == "Patients with serious AEs") {
      filtered_ae <- ae |> dplyr::filter(.data$AESER == "Y")
      title_var <- "Patients with Serious Adverse Events"
    } else {
      filtered_ae <- ae |> dplyr::filter(.data$AEOUT == "NOT RECOVERED/NOT RESOLVED")
      title_var <- "Patients with Unresolved or not Recovered Adverse Events"
    }

    plot_data <- filtered_ae |>
      dplyr::distinct(.data$USUBJID, .data$AESOC) |>
      dplyr::count(.data$AESOC, name = "n_patients")

    plot <- ggplot2::ggplot(plot_data, ggplot2::aes(x = "", .data[["n_patients"]], fill = .data$AESOC)) +
      ggplot2::geom_col(width = 1) +
      ggplot2::coord_polar(theta = "y") +
      ggplot2::theme_void() +
      ggplot2::labs(title = title_var)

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
    filter_dataset_name = "dm",
    filter_key = "USUBJID"
  )
}



# TODO noch richtiges CQM Beispiel nachbauen anstatt mpg Daten!!
mock_lineplot_app <- function() {
  # Create data list for module manager
  mpg <- ggplot2::mpg
  mpg$id <- as.character(seq_len(nrow(mpg))) # adding artificial IDs for the filter key argument of dv.manager

  #diamonds <- ggplot2::diamonds
  data_list <- list("dummy" = list("mpg" = mpg))
  #group_var <- "drv"

  create_line_plot <- function(mpg = mpg, group_var = "drv") {
    mpg_summary <- mpg |>
      dplyr::group_by(.data$year, .data[[group_var]]) |>
      dplyr::summarise(
        mean_hwy = mean(.data$hwy),
        .groups = "drop"
      )

    mock_lineplt <- ggplot2::ggplot(mpg_summary, ggplot2::aes(x = .data$year, y = .data$mean_hwy, colour = .data[[group_var]])) + #, color = .data[[group_var]] #color = .data[[group_var]]
      ggplot2::geom_line(linewidth = 0.3) +
      #geom_point() +
      ggplot2::labs(
        title = "Average Highway MPG by Drive Type",
        x = "Model Year",
        y = "Mean Highway MPG"
      ) +
      ggplot2::theme_minimal()

    mock_lineplt
  }

  plots <- mod_plots(module_id = "id_pl",
                     plot_function = create_line_plot,
                     ui_args = list(
                       group_var = list(label = "Choose variable for grouping: ")
                     ), # da ja kein Plot Objekt mehr der Wrapper Funktion übergeben wird, erzeuge ich jetzt selbst den Default mit den default_args. (vielleicht kann man das aber auch irgendwie anders und eleganter lösen.)
                     dataset_names = c("mpg"), # braucht man nur wenn man das macht, dass die Funktion auch andere zusätzliche Parameter haben darf. Ansonsten geht es auch mit formals.
                     #data_checks_function = NULL
  )

  # Launching the DaVinci app
  dv.manager::run_app(
    data = data_list,
    module_list = list("Plots" = plots),
    filter_dataset_name = "mpg",
    filter_key = "id"
  )

}


mock_pie_chart_app <- function() {

  # # loading dummy data and preparation
  dm <- pharmaversesdtm::dm
  adae <- pharmaverseadam::adae |> dplyr::filter(.data$EOSSTT == "DISCONTINUED")

  dm_2 <- pharmaversesdtm::dm |>
    dplyr::select(-.data[["SITEID"]]) |> # SITEID not in second dm
    dplyr::filter(.data[["RACE"]] %in% c("AMERICAN INDIAN OR ALASKA NATIVE", "WHITE")) # less levels in RACE
  adae_2 <- adae

  data_list <- list("dummy" = list("dm" = dm, "adae" = adae),
                    "dummy_2" = list("dm" = dm_2, "adae" = adae_2))

  create_pie_chart <- function(dm = dm,
                               adae = adae,
                               group_col = "AEDECOD",
                               filter_var = "NOT RECOVERED/NOT RESOLVED",
                               type = "with geom_col") {

    ae_flagged <- adae |> dplyr::mutate(disc = ifelse(.data$AEACN == "DRUG WITHDRAWN", TRUE, FALSE))
    #a print(group_col %in% names(ae_flagged))# A) AEs, that led to discontinuation
    disc_tbl <- ae_flagged |>
      dplyr::filter(.data$disc) |>
      dplyr::count(.data[[group_col]], name = "n") |>
      dplyr::rename_with(~"reason", dplyr::all_of(group_col))

    # B) Eine Sammelzeile für alle ohne Discontinuation
    nodisc_tbl <- ae_flagged |>
      dplyr::filter(!isTRUE(.data$disc)) |>
      dplyr::summarise(reason = "Not leading to discontinuation", n = dplyr::n())

    # C) Zusammenführen + Prozent
    result <- dplyr::bind_rows(disc_tbl, nodisc_tbl) |>
      dplyr::mutate(pct = .data$n / sum(.data$n))

    if (type == "with geom_col") {
      col_layer <- ggplot2::geom_col(width = 1, ggplot2::aes(x = "", y = .data$pct, fill = .data$reason))
    } else {
      col_layer <- ggplot2::geom_bar(width = 1, data = pharmaverseadam::adae, mapping = ggplot2::aes(x = factor(1), fill = .data$RACE))
    }

    plt <- ggplot2::ggplot(result) +
      col_layer +
      ggplot2::coord_polar(theta = "y", direction = 1) + ggplot2::theme_void()

    plt

  }

  # Module call
  plots <- mod_plots(module_id = "pie_chart",
                     plot_function = create_pie_chart,
                     ui_args = list(group_col = list(label = "Choose grouping column:", limit_to = c("AEDECOD", "AEHLGT", "AEHLT", "AESOC", "AELLT")),
                                    filter_var = list(label = "Which adverse events should be included=  ", limit_to = c("NOT RECOVERED/NOT RESOLVED", "FATAL")),
                                    type = list("Choose type: ", choices = c("with geom_col", "with geom_bar"))),
                     dataset_names = c("dm", "adae")
  )

  # Launching the DaVinci app
  dv.manager::run_app(
    data = data_list,
    module_list = list("Plots" = plots),
    filter_dataset_name = "dm",
    filter_key = "USUBJID"
  )
}

mock_plotly_plot <- function() {

  # loading dummy data and preparation
  dm <- pharmaversesdtm::dm
  data_list <- list("dummy" = list("dm" = dm))

  create_bar_chart <- function(dm = dm,
                               x_var = "SEX",
                               switch_to_ggplot = FALSE,
                               no_rows_in_plot = FALSE) {
    df <- dm |>
      dplyr::group_by(.data[[x_var]]) |>
      dplyr::summarise(mean_age = mean(.data$AGE, na.rm = TRUE))

    # Plotly Plot
    if (!switch_to_ggplot) {
      if (no_rows_in_plot) df <- df |> dplyr::filter(.data[[x_var]] == "x")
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
      plot <- ggplot2::ggplot(df, ggplot2::aes(x = .data[[x_var]])) +
        ggplot2::geom_col(ggplot2::aes(y = .data[["mean_age"]]))
    }
    return(plot)

  }

  # Module call
  plots <- mod_plots(module_id = "plotly_barchart",
                     # Apparently there are no Visits for any other choices. But also use that as a limitation,
                     # that the App Creator has to check such things themselves if filtered. And such specific data preparation, etc.
                     plot_function = create_bar_chart,
                     ui_args = list(),
                     dataset_names = c("dm"))

  # Launching the DaVinci app
  dv.manager::run_app(
    data = data_list,
    module_list = list("Plots" = plots),
    filter_dataset_name = "dm",
    filter_key = "USUBJID"
  )
}







