library(dplyr)
library(ggplot2)

# TODO noch richtiges CQM Beispiel nachbauen anstatt mpg Daten!!
mock_lineplot_app <- function() {
   # Create data list for module manager
   mpg <- ggplot2::mpg
   mpg$id <- as.character(seq_len(nrow(mpg))) # adding artificial IDs for the filter key argument of dv.manager

   #diamonds <- ggplot2::diamonds
   data_list <- list("dummy" = list("mpg" = mpg))
   #group_var <- "drv"

   create_line_plot <- function(mpg = mpg, group_var = "drv") {
      mpg_summary <- mpg %>%
         group_by(year, .data[[group_var]]) %>%
         summarise(
            mean_hwy = mean(hwy),
            .groups = "drop"
         )

      mock_lineplt <- ggplot(mpg_summary, aes(x = year, y = mean_hwy, colour = .data[[group_var]])) + #, color = .data[[group_var]] #color = .data[[group_var]]
         geom_line(linewidth = 0.3) +
         #geom_point() +
         labs(
            title = "Average Highway MPG by Drive Type",
            x = "Model Year",
            y = "Mean Highway MPG"
         ) +
         theme_minimal()

      mock_lineplt
   }

   plots <- mod_plots(module_id = "id_pl",
                      plot_function = create_line_plot,
                      ui_args = list(
                        group_var = list(label ="Choose variable for grouping: ")
                      ), # da ja kein Plot Objekt mehr der Wrapper Funktion übergeben wird, erzeuge ich jetzt selbst den Default mit den default_args. (vielleicht kann man das aber auch irgendwie anders und eleganter lösen.)
                      dataset_names = c("mpg"), # braucht man nur wenn man das macht, dass die Funktion auch andere zusätzliche Parameter haben darf. Ansonsten geht es auch mit formals.
                      #data_checks_function = NULL
   )

   # Launching the DaVinci app
   dv.manager::run_app(
      data = data_list,
      module_list = list("Plots" = plots),
      filter_data = "mpg",
      filter_key = "id"
   )

}
