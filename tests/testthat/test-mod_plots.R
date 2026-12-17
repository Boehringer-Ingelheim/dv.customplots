# Small dataset and plot functions shared by the tests of this file
test_datasets <- list(
  dm = data.frame(
    USUBJID = c("S1", "S2", "S3", "S4"),
    ARM = c("A", "A", "B", "B"),
    SEX = factor(c("F", "M", "F", "M")),
    AGE = c(30, 40, 50, 60),
    WEIGHT = c(70, 80, 90, 100)
  )
)

# ggplot2 plot function: y_var becomes a column selection, sex_levels a levels selection, add_points a checkbox
ggplot_function <- function(dm = NULL, y_var = "AGE", sex_levels = c("F", "M"), add_points = FALSE) {
  plot_data <- dm |> dplyr::filter(.data$SEX %in% sex_levels)
  plt <- ggplot2::ggplot(plot_data, ggplot2::aes(x = .data$ARM, y = .data[[y_var]])) +
    ggplot2::geom_col()
  if (add_points) plt <- plt + ggplot2::geom_point()
  plt
}

plotly_function <- function(dm = NULL, y_var = "AGE") {
  plotly::plot_ly(dm, x = ~ARM, y = dm[[y_var]], type = "bar")
}

# shiny::testServer() needs a server function whose first argument is called "id"
plots_server_for_test <- function(id, ...) plots_server(module_id = id, ...)

# Arguments of plots_server() shared by the tests; individual tests replace some of them
server_args <- function(...) {
  args <- list(
    id = "mod",
    subjid_var = "USUBJID",
    dataset_list = shiny::reactive(test_datasets),
    dataset_names = "dm",
    plot_function = ggplot_function,
    ui_args = list(),
    on_sbj_click = NULL
  )
  utils::modifyList(args, list(...))
}

# Sets the inputs that the browser would create when the module UI is rendered
set_initial_inputs <- function(session) {
  session$setInputs(
    y_var = "AGE", sex_levels = c("F", "M"), add_points = FALSE,
    plot_height = 0.5, text_size = 6, legend_status = TRUE, legend_position = "right",
    flip_axis = FALSE, add_labs_descriptions = TRUE, rotation_angle = 0, grid_linewidth = 0.5,
    enable_drilldown_tt = TRUE, user_opacity = 50, user_saturation = 50
  )
}


# Function mod_plots()
test_that("mod_plots() returns a DaVinci module definition." |>
            vdoc[["add_spec"]](specs$module_manager_integration), {

              result <- mod_plots(module_id = "mod", plot_function = ggplot_function, dataset_names = "dm")

              expect_named(result, c("ui", "server", "module_id", "meta"))
              expect_true(is.function(result$ui))
              expect_true(is.function(result$server))
              expect_identical(result$module_id, "mod")
              expect_identical(result$meta$dataset_info$all, "dm")
            })


# Function plots_ui()
test_that("plots_ui() creates a placeholder for each plot function argument and the plot outputs." |>
            vdoc[["add_spec"]](specs$ui_arguments), {

              ui_html <- as.character(plots_ui(module_id = "mod", app_creator_elements = names(formals(ggplot_function))))

              expect_match(ui_html, 'id="mod-div_y_var"', fixed = TRUE)
              expect_match(ui_html, 'id="mod-div_sex_levels"', fixed = TRUE)
              expect_match(ui_html, 'id="mod-girafe_plot"', fixed = TRUE)
              expect_match(ui_html, 'id="mod-plotly_plot"', fixed = TRUE)
              expect_match(ui_html, 'id="mod-drilldown_viewer"', fixed = TRUE)

              expect_error(plots_ui(module_id = "", app_creator_elements = NULL))
            })


# Function plots_server()
test_that("plots_server() renders the App Creator UI elements derived from the plot function." |>
            vdoc[["add_spec"]](specs$ui_arguments), {

              shiny::testServer(plots_server_for_test, args = server_args(), {
                set_initial_inputs(session)

                expect_match(output[["div_y_var"]]$html, 'id="mod-y_var"', fixed = TRUE)
                expect_match(output[["div_sex_levels"]]$html, 'id="mod-sex_levels"', fixed = TRUE)
                expect_match(output[["div_add_points"]]$html, 'id="mod-add_points"', fixed = TRUE)
              })
            })


test_that("plots_server() creates the ggplot2 plot with the selected datasets and UI values." |>
            vdoc[["add_spec"]](c(specs$plot_rendering, specs$data_handling)), {

              shiny::testServer(plots_server_for_test, args = server_args(), {
                set_initial_inputs(session)

                result <- plt_by_app_creator()
                expect_identical(result$class, "ggplot")
                expect_identical(nrow(result$plot$data), nrow(test_datasets$dm))
              })
            })


test_that("plots_server() updates the plot when the App User changes a UI element." |>
            vdoc[["add_spec"]](specs$argument_updates), {

              shiny::testServer(plots_server_for_test, args = server_args(), {
                set_initial_inputs(session)
                expect_length(plt_by_app_creator()$plot$layers, 1)

                session$setInputs(sex_levels = "F", add_points = TRUE)

                result <- plt_by_app_creator()$plot
                expect_identical(as.character(result$data$SEX), c("F", "F"))
                expect_length(result$layers, 2)
              })
            })


test_that("plots_server() renders plots created with plotly." |>
            vdoc[["add_spec"]](specs$plot_rendering), {

              shiny::testServer(plots_server_for_test, args = server_args(plot_function = plotly_function), {
                set_initial_inputs(session)

                expect_identical(plt_by_app_creator()$class, "plotly")
                expect_true(inherits(output[["plotly_plot"]], "json"))
              })
            })


test_that("plots_server() shows the message returned by the plot function instead of a plot." |>
            vdoc[["add_spec"]](specs$module_structure), {

              # the default settings must produce a plot; the message is returned only for the settings chosen below
              message_function <- function(dm = NULL, y_var = "AGE", sex_levels = c("F", "M"), add_points = FALSE) {
                if (add_points) return("No data available for this selection")
                ggplot_function(dm = dm, y_var = y_var, sex_levels = sex_levels)
              }

              shiny::testServer(plots_server_for_test, args = server_args(plot_function = message_function), {
                set_initial_inputs(session)
                expect_identical(plt_by_app_creator()$class, "ggplot")

                session$setInputs(add_points = TRUE)

                expect_error(plt_by_app_creator(), "No data available for this selection")
              })
            })


test_that("plots_server() shows a message when a dataset has no rows." |>
            vdoc[["add_spec"]](specs$module_structure), {

              empty_list <- list(dm = test_datasets$dm[0, ])

              shiny::testServer(plots_server_for_test, args = server_args(dataset_list = shiny::reactive(empty_list)), {
                set_initial_inputs(session)

                expect_error(v_dataset_list(), "No data available for the following datasets: dm")
              })
            })


test_that("plots_server() calls on_sbj_click and returns the subject id selected in the drill-down table." |>
            vdoc[["add_spec"]](specs$module_manager_integration), {

              clicks <- 0
              on_sbj_click <- function() clicks <<- clicks + 1

              shiny::testServer(plots_server_for_test, args = server_args(on_sbj_click = on_sbj_click), {
                set_initial_inputs(session)

                session$setInputs(selected_subject_id = "S2")

                expect_identical(session$returned$subj_id(), "S2")
                expect_identical(clicks, 1)
              })
            })
