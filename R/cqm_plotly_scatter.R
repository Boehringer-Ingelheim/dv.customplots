cqm_plotly_scatter <- function() {
   library(plotly)
   library(tidyr)
   library(dplyr)
   # # loading dummy data and preparation
   dm <- pharmaversesdtm::dm
   vs <- pharmaversesdtm::vs


   data_list <- list("dummy" = list("vs" = vs, "dm" = dm))


   create_scatter_plot <- function(vs = vs, dm = dm, levels = c("F","M"))  {
      # Plot specific data preparation
      filtered_subjects <- dm |>
         filter(SEX %in% levels) |>
         select(USUBJID, SEX)

      plot_data <- vs |>
         filter(VSTESTCD %in% c("HEIGHT", "WEIGHT")) |>
         select(USUBJID, VISIT, VSTESTCD, VSSTRESN) |>
         pivot_wider(names_from = VSTESTCD, values_from = VSSTRESN) |>
         drop_na(HEIGHT, WEIGHT) |>
         inner_join(filtered_subjects, by = "USUBJID")


      # Plot Creation
      plot <- plot_ly(
         data = plot_data,
         x = ~HEIGHT,
         y = ~WEIGHT,
         color = ~SEX,
         type = "scatter",
         mode = "markers",
         marker = list(size = 12)
      ) %>%
         layout(
            template = "plotly_white",
            xaxis = list(
               title = list(
                  text = "HEIGHT",
                  font = list(size = 20)
               ),
               tickfont = list(size = 16)
            ),
            yaxis = list(
               title = list(
                  text = "WEIGHT",
                  font = list(size = 20)
               ),
               tickfont = list(size = 16)
            ),
            legend = list(title = list(text = "SEX"))
         )

      return(plot)
   }


   # Module call
   plots <- mod_plots(module_id = "cqm_scatter",
                      plot_function = create_scatter_plot,
                      ui_args = list(levels = list(label = "Select SEX to include: ")),
                      dataset_names = c("dm", "vs"))




   # Launching the DaVinci app
   dv.manager::run_app(
      data = data_list,
      module_list = list("Plots" = plots),
      filter_data = "dm",
      filter_key = "USUBJID"
   )
}
