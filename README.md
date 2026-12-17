# dv.customplots

<!-- badges: start -->

<!-- badges: end -->

The {dv.customplots} module integrates custom visualisations into DaVinci
applications. App Creators supply their own plot function, written with
{ggplot2} or {plotly}, and the module turns it into an interactive module:
it creates input controls from the arguments of the plot function, keeps
their choices consistent with the data, and adds cosmetic and
interactivity settings for App Users.

![](man/figures/README-dv.customplots_UI.png)

The module is designed to integrate seamlessly with the DaVinci
{dv.manager} package and supports framework-level features such as global
filtering, study switching and bookmarking.

## Features

### Input controls from the plot function

Every argument of the plot function that is not a dataset becomes an
input control, based on its default value:

- **Character value**: a single-choice dropdown. If the value is a column
  name of one of the datasets, the App User can choose between the columns
  of the same type. If it is a level of a factor column, the App User can
  choose between the levels of that column.
- **Character vector** (e.g. `c("F", "M")`): a multiple-choice dropdown,
  for example to select several levels of a factor column.
- **Logical value**: a checkbox.

Choices derived from the data are updated when the data change through
global filtering or study switching, so that only valid choices are
offered. Labels, choices and the columns offered can be configured with
the `ui_args` parameter.

### Messages instead of plots

Instead of a plot, the plot function can return a character string. It is
shown to the App User in place of the plot, for example to explain that a
selected combination of settings has no data.

### Cosmetic settings

For {ggplot2} plots, App Users can adjust the plot height, text size,
legend, axes (flipping, descriptive labels, label rotation and tick
intervals) and grid lines. For plots using `ggplot2::facet_wrap()`, they
can also change the number of panel rows or columns, the panel title
position and labelling.

In addition, the module offers settings such as colour, opacity, size or
line type for these layer types, as long as the aesthetic is not mapped
to a dataset variable:

- `ggplot2::geom_bar()`
- `ggplot2::geom_boxplot()`
- `ggplot2::geom_col()`
- `ggplot2::geom_line()`
- `ggplot2::geom_point()`
- `ggplot2::geom_step()`
- `ggplot2::geom_text()`

### Tooltips and drill-down

For the supported layer types (except `ggplot2::geom_text()`), the module
makes the plot interactive: hovering over a plot element shows a tooltip,
and selecting it shows a drill-down table with the underlying records
below the plot. If a {dv.papo} module is part of the app and its module
id is passed to `mod_plots()` as `receiver_id`, subject identifiers in
the drill-down table link to the subject's patient profile.

{plotly} plots are rendered as they are, without additional cosmetic or
interactivity settings.

## Installation

``` r
if (!require("remotes")) install.packages("remotes")
remotes::install_github("Boehringer-Ingelheim/dv.customplots")
```

## Example

{dv.customplots} provides mock functions to launch the module with dummy
data from the {pharmaversesdtm} R package for demonstration purposes:

``` r
dv.customplots::mock_lineplot_app()
```

To launch the module with your own data and plot function, add the
module to your module list. An example how the module can be used is
shown below:

``` r
library(dv.customplots)
# Create a data list with example data
data_list <- list(
  "dummy" = list(
    "dm" = pharmaversesdtm::dm,
    "vs" = pharmaversesdtm::vs
  )
)

# Plot function: the arguments dm and vs receive the datasets,
# group_var and show_points become input controls
plot_mean_sysbp <- function(dm = NULL, vs = NULL, group_var = "ARM", show_points = FALSE) {
  sysbp_means <- vs |>
    dplyr::filter(.data$VSTESTCD == "SYSBP", .data$VISITNUM %in% 1:13) |>
    dplyr::inner_join(dplyr::select(dm, dplyr::all_of(c("USUBJID", group_var))), by = "USUBJID") |>
    dplyr::group_by(.data$VISITNUM, .data[[group_var]]) |>
    dplyr::summarise(mean_sysbp = mean(.data$VSSTRESN, na.rm = TRUE), .groups = "drop")

  if (nrow(sysbp_means) == 0) return("No data available for this selection")

  plot <- ggplot2::ggplot(sysbp_means,
                          ggplot2::aes(x = .data$VISITNUM, y = .data$mean_sysbp, colour = .data[[group_var]])) +
    ggplot2::geom_line() +
    ggplot2::labs(x = "Visit Number", y = "Mean Systolic Blood Pressure (mmHg)")
  if (show_points) plot <- plot + ggplot2::geom_point()
  plot
}

# Specifying the module
custom_plot <- mod_plots(module_id = "id_cp",
                         plot_function = plot_mean_sysbp,
                         dataset_names = c("dm", "vs"),
                         subjid_var = "USUBJID",
                         ui_args = list(group_var = list(label = "Group by: ",
                                                         limit_to = c("ARM", "SEX", "RACE")),
                                        show_points = list(label = "Show points")))

# Launching the DaVinci app
dv.manager::run_app(
  data = data_list,
  module_list = list(
    "Custom Plot" = custom_plot
  ),
  filter_dataset_name = "dm",
  filter_key = "USUBJID"
)
```

The plot function must meet the following requirements:

- It has one argument for each dataset listed in `dataset_names`, named
  like the dataset (e.g. `dm`). The module passes the (filtered) datasets
  to these arguments.

- All other arguments have a default value of type character or logical.
  The default value determines the input control and is used when the app
  starts.

- All arguments, including the dataset arguments, have a default value
  (e.g. `NULL` for the datasets).

- It returns a {ggplot2} plot, a {plotly} plot or a character string.

The configuration of the input controls through `ui_args` and all
module parameters are described in the help page of `mod_plots()`.
