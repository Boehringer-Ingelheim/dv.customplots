# Dataset and plot function shared by the get_app_creator_ui() and create_ui_elements() tests
dataset_list <- list(
  dm = data.frame(
    AGE = c(30, 40),
    WEIGHT = c(70, 80),
    SEX = factor(c("F", "M")),
    ARM = c("A", "B")
  )
)

plot_function <- function(dm = NULL, y_var = "AGE", sex_levels = c("F", "M"), point_colour = "red", show_legend = TRUE) NULL

# Builds one capability entry, as produced by the inspect_geom_*_layer() and assign_cosmetic_ui_ids() functions
capability <- function(id, value, possible = TRUE) {
  list(possible = possible, value = value, layerfield = "aes_params", id = id)
}

# Returns TRUE if the HTML of a cosmetic UI element contains an input with the given namespaced id
has_input_id <- function(ui, id) {
  grepl(paste0('id="', id, '"'), as.character(ui$ui_elem), fixed = TRUE)
}


# Function update_ui_element()
test_that("update_ui_element() updates select and checkbox inputs and selects the first choice when no value is given." |>
            vdoc[["add_spec"]](specs$argument_updates),
          {

            calls <- list()
            local_mocked_bindings(
              updateSelectInput = function(...) calls$select <<- list(...),
              updateCheckboxInput = function(...) calls$checkbox <<- list(...),
              .package = "shiny"
            )

            expect_true(update_ui_element(session = NULL, id = "y_var", type = "select", value = NULL,
                                          choices = c("AGE", "WEIGHT"), input = list()))
            expect_identical(calls$select$selected, "AGE")
            expect_identical(calls$select$choices, c("AGE", "WEIGHT"))

            expect_true(update_ui_element(session = NULL, id = "y_var", type = "select", value = "WEIGHT",
                                          choices = c("AGE", "WEIGHT"), input = list()))
            expect_identical(calls$select$selected, "WEIGHT")

            expect_true(update_ui_element(session = NULL, id = "show_legend", type = "checkbox", value = FALSE, input = list()))
            expect_false(calls$checkbox$value)

            expect_false(update_ui_element(session = NULL, id = "other", type = "numeric", value = 1, input = list()))
          })


# Function get_app_creator_ui()
test_that("get_app_creator_ui() derives the UI configuration and the data rules from the plot function parameters." |>
            vdoc[["add_spec"]](specs$ui_arguments),
          {

            result <- get_app_creator_ui(plot_function = plot_function,
                                         ui_args = list(point_colour = list(choices = c("red", "blue"))),
                                         datasets = dataset_list)

            # the dataset parameter does not get a UI element
            expect_named(result, c("y_var", "sex_levels", "point_colour", "show_legend"))

            # default value is a column name -> column selection
            expect_identical(result$y_var$element_type, "select")
            expect_identical(result$y_var$rules[[1]]$type, "prepared_column_selection")
            expect_identical(result$y_var$rules[[1]]$datatype_for_col, "numeric")
            expect_identical(result$y_var$rules[[1]]$reactive_sources$dataset, "dm")

            # default value are factor levels -> levels selection, multiple because the default has more than one element
            expect_identical(result$sex_levels$rules[[1]]$type, "prepared_levels_selection")
            expect_identical(result$sex_levels$rules[[1]]$static_sources$column, "SEX")
            expect_true(result$sex_levels$body$multiple)

            # choices specified by the App Creator
            expect_true(result$point_colour$choices_from_app_creator)
            expect_identical(result$point_colour$body$choices, c("red", "blue"))

            # logical default value -> checkbox
            expect_identical(result$show_legend$element_type, "checkbox")
            expect_identical(result$show_legend$body$label, "Apply show_legend")
          })


test_that("get_app_creator_ui() uses the label specified in ui_args." |>
            vdoc[["add_spec"]](specs$ui_arguments),
          {

            result <- get_app_creator_ui(plot_function = plot_function,
                                         ui_args = list(point_colour = list(choices = c("red", "blue")),
                                                        y_var = list(label = "Y axis variable")),
                                         datasets = dataset_list)

            expect_identical(result$y_var$body$label, "Y axis variable")
          })


test_that("get_app_creator_ui() fails for an invalid plot function or invalid ui_args." |>
            vdoc[["add_spec"]](specs$module_structure),
          {

            # parameter without default value
            expect_error(get_app_creator_ui(function(dm, y_var = "AGE") NULL, ui_args = NULL, datasets = dataset_list),
                         "must have default values")

            # select input without data-derived choices and without choices in ui_args
            expect_error(get_app_creator_ui(function(dm = NULL, point_colour = "red") NULL, ui_args = NULL, datasets = dataset_list),
                         "point_colour must have choices")

            # ui_args entry that is not a parameter of the plot function
            expect_error(get_app_creator_ui(function(dm = NULL, show_legend = TRUE) NULL,
                                            ui_args = list(wrong_name = list(label = "x")), datasets = dataset_list),
                         "wrong_name")
          })


# Function create_ui_elements()
test_that("create_ui_elements() creates namespaced inputs and uses restored values when bookmarking." |>
            vdoc[["add_spec"]](specs$ui_arguments),
          {

            app_creator_ui <- get_app_creator_ui(plot_function = plot_function,
                                                 ui_args = list(point_colour = list(choices = c("red", "blue"))),
                                                 datasets = dataset_list)

            result <- create_ui_elements(app_creator_ui = app_creator_ui, ns = shiny::NS("mod"),
                                         restoring_values = list(show_legend = FALSE))

            expect_identical(unname(vapply(result, `[[`, character(1), "id")),
                             c("y_var", "sex_levels", "point_colour", "show_legend"))

            colour_html <- as.character(result$point_colour$element)
            expect_match(colour_html, 'id="mod-point_colour"', fixed = TRUE)
            expect_match(colour_html, '<option value="red" selected>', fixed = TRUE)

            # checkbox default is TRUE but the restored value FALSE is used
            legend_html <- as.character(result$show_legend$element)
            expect_match(legend_html, 'id="mod-show_legend"', fixed = TRUE)
            expect_false(grepl("checked", legend_html))
          })


# Function assign_cosmetic_ui_ids()
test_that("assign_cosmetic_ui_ids() creates ids from the layer type, layer position and element name." |>
            vdoc[["add_spec"]](specs$ui_arguments),
          {

            layer_list <- list(
              elements = list(size = list(possible = TRUE), alpha = list(possible = TRUE)),
              layer_type = "geom_point",
              layer_position = 2
            )

            result <- assign_cosmetic_ui_ids(layer_list)

            expect_identical(result$layer_id, "geom_point_2")
            expect_identical(result$elements$size$id, "geom_point_2_size")
            expect_identical(result$elements$alpha$id, "geom_point_2_alpha")
          })


# Function get_cosmetic_geom_point_ui()
test_that("get_cosmetic_geom_point_ui() creates inputs only for the possible settings." |>
            vdoc[["add_spec"]](specs$ui_arguments),
          {

            layer_capabilities <- list(
              size = capability("geom_point_1_size", 1.5),
              alpha = capability("geom_point_1_alpha", NULL, possible = FALSE),
              shape = capability("geom_point_1_shape", 19),
              fill = capability("geom_point_1_fill", "black")
            )

            result <- get_cosmetic_geom_point_ui(layer_capabilities = layer_capabilities, ns = shiny::NS("mod"))

            expect_null(result[[2]])
            expect_identical(result[[1]]$ui_id, "geom_point_1_size")
            expect_true(has_input_id(result[[1]], "mod-geom_point_1_size"))
            expect_true(has_input_id(result[[3]], "mod-geom_point_1_shape"))
            expect_true(has_input_id(result[[4]], "mod-geom_point_1_fill"))
          })


# Function get_cosmetic_geom_text_ui()
test_that("get_cosmetic_geom_text_ui() creates inputs only for the possible settings." |>
            vdoc[["add_spec"]](specs$ui_arguments),
          {

            layer_capabilities <- list(
              alpha = capability("geom_text_1_alpha", 1),
              size = capability("geom_text_1_size", 3),
              colour = capability("geom_text_1_colour", NULL, possible = FALSE),
              vjust = capability("geom_text_1_vjust", 0.5),
              hjust = capability("geom_text_1_hjust", 0.5)
            )

            result <- get_cosmetic_geom_text_ui(layer_capabilities = layer_capabilities, ns = shiny::NS("mod"))

            expect_null(result[[3]])
            expect_true(has_input_id(result[[1]], "mod-geom_text_1_alpha"))
            expect_true(has_input_id(result[[4]], "mod-geom_text_1_vjust"))
          })


# Function get_cosmetic_geom_bar_ui()
test_that("get_cosmetic_geom_bar_ui() creates inputs only for the possible settings." |>
            vdoc[["add_spec"]](specs$ui_arguments),
          {

            layer_capabilities <- list(
              alpha = capability("geom_bar_1_alpha", 1),
              fill = capability("geom_bar_1_fill", NULL, possible = FALSE),
              colour = capability("geom_bar_1_colour", "None")
            )

            result <- get_cosmetic_geom_bar_ui(layer_capabilities = layer_capabilities, ns = shiny::NS("mod"))

            expect_null(result[[2]])
            expect_true(has_input_id(result[[1]], "mod-geom_bar_1_alpha"))
            expect_true(has_input_id(result[[3]], "mod-geom_bar_1_colour"))
          })


# Function get_cosmetic_geom_boxplot_ui()
test_that("get_cosmetic_geom_boxplot_ui() creates inputs for aesthetics and geom parameters that are possible." |>
            vdoc[["add_spec"]](specs$ui_arguments),
          {

            layer_capabilities <- list(
              alpha = capability("geom_boxplot_1_alpha", 1),
              fill = capability("geom_boxplot_1_fill", "white"),
              linetype = capability("geom_boxplot_1_linetype", "solid"),
              linewidth = capability("geom_boxplot_1_linewidth", 0.5),
              staplewidth = capability("geom_boxplot_1_staplewidth", 0),
              outlier.size = capability("geom_boxplot_1_outlier.size", 1.5),
              outlier.colour = capability("geom_boxplot_1_outlier.colour", NULL, possible = FALSE),
              outlier.alpha = capability("geom_boxplot_1_outlier.alpha", 1)
            )

            result <- get_cosmetic_geom_boxplot_ui(layer_capabilities = layer_capabilities, ns = shiny::NS("mod"))

            expect_length(result, 8)
            expect_null(result[[7]])
            expect_true(has_input_id(result[[2]], "mod-geom_boxplot_1_fill"))
            expect_true(has_input_id(result[[6]], "mod-geom_boxplot_1_outlier.size"))
          })


# Function get_cosmetic_geom_line_ui()
test_that("get_cosmetic_geom_line_ui() creates inputs only for the possible settings." |>
            vdoc[["add_spec"]](specs$ui_arguments),
          {

            layer_capabilities <- list(
              alpha = capability("geom_line_1_alpha", 1),
              linetype = capability("geom_line_1_linetype", 1),
              linewidth = capability("geom_line_1_linewidth", 0.5),
              colour = capability("geom_line_1_colour", NULL, possible = FALSE)
            )

            result <- get_cosmetic_geom_line_ui(layer_capabilities = layer_capabilities, ns = shiny::NS("mod"))

            expect_null(result[[4]])
            expect_true(has_input_id(result[[1]], "mod-geom_line_1_alpha"))
            expect_true(has_input_id(result[[2]], "mod-geom_line_1_linetype"))
          })


# Function get_cosmetic_geom_step_ui()
test_that("get_cosmetic_geom_step_ui() creates inputs only for the possible settings." |>
            vdoc[["add_spec"]](specs$ui_arguments),
          {

            layer_capabilities <- list(
              alpha = capability("geom_step_1_alpha", 1),
              linetype = capability("geom_step_1_linetype", NULL, possible = FALSE),
              linewidth = capability("geom_step_1_linewidth", 0.5),
              colour = capability("geom_step_1_colour", "black")
            )

            result <- get_cosmetic_geom_step_ui(layer_capabilities = layer_capabilities, ns = shiny::NS("mod"))

            expect_null(result[[2]])
            expect_true(has_input_id(result[[3]], "mod-geom_step_1_linewidth"))
            expect_true(has_input_id(result[[4]], "mod-geom_step_1_colour"))
          })


# Function get_cosmetic_geom_col_ui()
test_that("get_cosmetic_geom_col_ui() creates inputs only for the possible settings." |>
            vdoc[["add_spec"]](specs$ui_arguments),
          {

            layer_capabilities <- list(
              alpha = capability("geom_col_1_alpha", 1),
              fill = capability("geom_col_1_fill", "grey35"),
              linetype = capability("geom_col_1_linetype", NULL, possible = FALSE),
              linewidth = capability("geom_col_1_linewidth", NULL, possible = FALSE),
              colour = capability("geom_col_1_colour", "grey50", possible = FALSE)
            )

            result <- get_cosmetic_geom_col_ui(layer_capabilities = layer_capabilities, ns = shiny::NS("mod"))

            expect_null(result[[3]])
            expect_null(result[[5]])
            expect_true(has_input_id(result[[1]], "mod-geom_col_1_alpha"))
            expect_true(has_input_id(result[[2]], "mod-geom_col_1_fill"))
          })


# Function get_columns_with_labels()
test_that("get_columns_with_labels() names the columns with their labels where a label exists." |>
            vdoc[["add_spec"]](specs$ui_arguments),
          {

            dataset <- data.frame(AGE = c(30, 40), SEX = c("F", "M"))
            attr(dataset$AGE, "label") <- "Age in years"

            result <- get_columns_with_labels(dataset = dataset, columns = c("AGE", "SEX"))

            expect_identical(result, c(`AGE  [Age in years]` = "AGE", SEX = "SEX"))
          })


# Function rename_columns_with_labels()
test_that("rename_columns_with_labels() adds the labels to the column names where a label exists." |>
            vdoc[["add_spec"]](specs$ui_arguments),
          {

            dataset <- data.frame(AGE = c(30, 40), SEX = c("F", "M"))
            attr(dataset$AGE, "label") <- "Age in years"

            result <- rename_columns_with_labels(dataset)

            expect_named(result, c("AGE [Age in years]", "SEX"))
          })


# Function column_with_label_for_tt()
test_that("column_with_label_for_tt() adds the label to the column name where a label exists." |>
            vdoc[["add_spec"]](specs$ui_arguments),
          {

            dataset <- data.frame(AGE = c(30, 40), SEX = c("F", "M"))
            attr(dataset$AGE, "label") <- "Age in years"

            expect_identical(column_with_label_for_tt(dataset, "AGE"), "AGE [Age in years]")
            expect_identical(column_with_label_for_tt(dataset, "SEX"), "SEX")
          })


# Function create_section_header()
test_that("create_section_header() names the layer and adds the layer position only when needed." |>
            vdoc[["add_spec"]](specs$ui_arguments),
          {

            one_point_layer <- list(list(layer_type = "geom_point"), list(layer_type = "geom_line"))
            two_point_layers <- list(list(layer_type = "geom_point"), list(layer_type = "geom_point"))
            layer <- list(layer_type = "geom_point", layer_position = 2)

            expect_identical(create_section_header(layer, one_point_layer), "Settings for Scatter Plot ")
            expect_identical(create_section_header(layer, two_point_layers), "Settings for Scatter Plot (at layer position 2)")
          })


# Function create_cosmetic_ui_elements()
test_that("create_cosmetic_ui_elements() returns one entry per layer with the namespaced inputs of the possible settings." |>
            vdoc[["add_spec"]](specs$ui_arguments),
          {

            plot_capabilities <- list(
              geom_point = list(
                list(layer_position = 1, layer_type = "geom_point",
                     elements = list(size = capability("geom_point_1_size", 1.5),
                                     alpha = capability("geom_point_1_alpha", NULL, possible = FALSE)))
              ),
              geom_line = list(
                list(layer_position = 2, layer_type = "geom_line",
                     elements = list(linewidth = capability("geom_line_2_linewidth", 0.5)))
              )
            )

            result <- create_cosmetic_ui_elements(plot_capabilities = plot_capabilities, module_id = "mod")

            expect_length(result, 2)
            expect_identical(result[[1]]$layer_position, 1)
            expect_identical(result[[1]]$layer_type, "geom_point")
            expect_length(result[[1]]$geom_ui, 1) # the not possible alpha setting is removed
            expect_true(has_input_id(result[[1]]$geom_ui[[1]], "mod-geom_point_1_size"))
            expect_identical(result[[2]]$layer_type, "geom_line")
          })


# Function create_faceting_ui_elements()
test_that("create_faceting_ui_elements() creates the faceting inputs and limits the dimension to the number of panels." |>
            vdoc[["add_spec"]](specs$ui_arguments),
          {

            faceting_capabilities <- list(
              used_dimension = "cols",
              amount_panels = 3,
              n_dimension_val = 2,
              strip_pos = "top",
              used_labeling = "Only values",
              choices_for_labeling = list(`Only values` = ggplot2::label_value, `Variable names + values` = ggplot2::label_both)
            )

            result <- create_faceting_ui_elements(faceting_capabilities = faceting_capabilities, module_id = "mod",
                                                  old_dim_value = 5, old_position_value = NULL, old_labeling_choice = NULL)

            expect_named(result, c("dimension_elem", "position_elem", "labeling_elem"))
            dimension_html <- as.character(result$dimension_elem)
            expect_match(dimension_html, 'id="mod-faceting_dimension_n"', fixed = TRUE)
            expect_match(dimension_html, 'value="3"', fixed = TRUE) # 5 is reduced to the 3 available panels
            expect_match(as.character(result$position_elem), 'id="mod-strip_position"', fixed = TRUE)
            expect_match(as.character(result$labeling_elem), '<option value="Only values" selected>', fixed = TRUE)
          })


# Function ui_element_in_div()
test_that("ui_element_in_div() wraps an input together with its label in a div." |>
            vdoc[["add_spec"]](specs$ui_arguments),
          {

            result <- ui_element_in_div(ui_element = shiny::numericInput("size", label = NULL, value = 1),
                                        label = "Set size: ", margin_left = "10px")

            expect_s3_class(result, "shiny.tag")
            expect_match(as.character(result), "Set size: ", fixed = TRUE)
            expect_match(as.character(result), 'id="size"', fixed = TRUE)
          })


# Function checkbox_in_div()
test_that("checkbox_in_div() wraps a checkbox in a div." |>
            vdoc[["add_spec"]](specs$ui_arguments),
          {

            result <- checkbox_in_div(ui_element = shiny::checkboxInput("flip", label = "Flip"), margin_left = "10px")

            expect_s3_class(result, "shiny.tag")
            expect_match(as.character(result), 'id="flip"', fixed = TRUE)
          })


# Function slider_in_div()
test_that("slider_in_div() wraps a slider in a div." |>
            vdoc[["add_spec"]](specs$ui_arguments),
          {

            result <- slider_in_div(ui_element = shiny::sliderInput("width", label = NULL, min = 1, max = 10, value = 5),
                                    margin_left = "10px")

            expect_s3_class(result, "shiny.tag")
            expect_match(as.character(result), 'id="width"', fixed = TRUE)
          })


# Function select_in_div()
test_that("select_in_div() wraps a select input together with its label in a div." |>
            vdoc[["add_spec"]](specs$ui_arguments),
          {

            result <- select_in_div(ui_element = shiny::selectInput("colour", label = NULL, choices = c("red", "blue")),
                                    label = "Set colour: ", margin_left = "10px")

            expect_s3_class(result, "shiny.tag")
            expect_match(as.character(result), "Set colour: ", fixed = TRUE)
            expect_match(as.character(result), 'id="colour"', fixed = TRUE)
          })
