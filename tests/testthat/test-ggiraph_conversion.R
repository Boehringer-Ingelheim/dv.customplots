# Small dataset shared by the tests of this file; ARM carries a label to check labelled tooltips
plot_data <- data.frame(
  USUBJID = c("S1", "S2", "S3", "S4"),
  ARM = c("A", "A", "B", "B"),
  SEX = c("F", "M", "F", "M"),
  AGE = c(30, 40, 50, 60),
  VISIT = c(1, 2, 1, 2)
)
attr(plot_data$ARM, "label") <- "Treatment Arm"

# Builds the plot and returns the first layer together with the columns used for tooltip and data id,
# as substitute_with_interactive_layers() does before calling the replace_geom_*_with_interactive() functions
prepare_layer <- function(plot_obj, subjid_var = "USUBJID") {
  built_plot <- ggplot2::ggplot_build(plot_obj)$plot
  layer <- built_plot$layers[[1]]
  cols <- get_aggregation_vars_for_layer(built_plot = built_plot, built_layer = layer, subjid_var = subjid_var)
  list(plot = built_plot, layer = layer, cols = cols)
}


# Function substitute_with_interactive_layers()
test_that("substitute_with_interactive_layers() replaces supported layers with interactive layers and keeps unsupported ones." |>
            vdoc[["add_spec"]](specs$plot_rendering),
          {

            plot_obj <- ggplot2::ggplot(plot_data, ggplot2::aes(x = AGE, y = VISIT)) +
              ggplot2::geom_point() +
              ggplot2::geom_smooth(method = "lm", formula = y ~ x)

            result <- substitute_with_interactive_layers(ggplot_obj = plot_obj, subjid_var = "USUBJID")

            expect_length(result$layers, 2)
            expect_s3_class(result$layers[[1]]$geom, "GeomInteractivePoint")
            expect_true(all(startsWith(result$layers[[1]]$data$dataid, "LAYER_POS=1||")))
            expect_s3_class(result$layers[[2]]$geom, "GeomSmooth") # not supported, left unchanged
          })


# Function replace_geom_bar_with_interactive()
test_that("replace_geom_bar_with_interactive() converts a geom_bar layer into an interactive layer." |>
            vdoc[["add_spec"]](specs$plot_rendering),
          {

            prep <- prepare_layer(ggplot2::ggplot(plot_data, ggplot2::aes(x = ARM, fill = SEX)) + ggplot2::geom_bar())

            result <- replace_geom_bar_with_interactive(ggplot_layer = prep$layer, ggplot_obj = prep$plot, subjid_var = "USUBJID",
                                                        layer_position = 1, cols_for_tt_aggregation = prep$cols$for_tt,
                                                        cols_for_dataid_aggregation = prep$cols$for_dataid)

            expect_s3_class(result$geom, "GeomInteractiveBar")
            expect_true(all(c("tt", "dataid") %in% names(result$data)))
          })


# Function replace_geom_col_with_interactive()
test_that("replace_geom_col_with_interactive() converts a geom_col layer into an interactive layer." |>
            vdoc[["add_spec"]](specs$plot_rendering),
          {

            prep <- prepare_layer(ggplot2::ggplot(plot_data, ggplot2::aes(x = ARM, y = AGE, fill = SEX)) + ggplot2::geom_col())

            result <- replace_geom_col_with_interactive(ggplot_layer = prep$layer, ggplot_obj = prep$plot, subjid_var = "USUBJID",
                                                        layer_position = 1, cols_for_tt_aggregation = prep$cols$for_tt,
                                                        cols_for_dataid_aggregation = prep$cols$for_dataid)

            expect_s3_class(result$geom, "GeomInteractiveCol")
            expect_true(all(c("tt", "dataid") %in% names(result$data)))
          })


# Function replace_geom_point_with_interactive()
test_that("replace_geom_point_with_interactive() converts a geom_point layer and leaves other layers unchanged." |>
            vdoc[["add_spec"]](specs$plot_rendering),
          {

            prep <- prepare_layer(ggplot2::ggplot(plot_data, ggplot2::aes(x = AGE, y = VISIT)) + ggplot2::geom_point())

            result <- replace_geom_point_with_interactive(ggplot_layer = prep$layer, ggplot_obj = prep$plot, subjid_var = "USUBJID",
                                                          layer_position = 1, cols_for_tt_aggregation = prep$cols$for_tt,
                                                          cols_for_dataid_aggregation = prep$cols$for_dataid)

            expect_s3_class(result$geom, "GeomInteractivePoint")
            expect_true(all(c("tt", "dataid") %in% names(result$data)))

            line_prep <- prepare_layer(ggplot2::ggplot(plot_data, ggplot2::aes(x = VISIT, y = AGE)) + ggplot2::geom_line())
            result_unchanged <- replace_geom_point_with_interactive(ggplot_layer = line_prep$layer, ggplot_obj = line_prep$plot,
                                                                    subjid_var = "USUBJID", layer_position = 1,
                                                                    cols_for_tt_aggregation = NULL, cols_for_dataid_aggregation = NULL)
            expect_identical(result_unchanged, line_prep$layer)
          })


# Function replace_geom_line_with_interactive()
test_that("replace_geom_line_with_interactive() converts a geom_line layer into an interactive layer." |>
            vdoc[["add_spec"]](specs$plot_rendering),
          {

            prep <- prepare_layer(ggplot2::ggplot(plot_data, ggplot2::aes(x = VISIT, y = AGE, colour = ARM)) + ggplot2::geom_line())

            result <- replace_geom_line_with_interactive(ggplot_layer = prep$layer, ggplot_obj = prep$plot, subjid_var = "USUBJID",
                                                         layer_position = 1, cols_for_tt_aggregation = prep$cols$for_tt,
                                                         cols_for_dataid_aggregation = prep$cols$for_dataid)

            expect_s3_class(result$geom, "GeomInteractiveLine")
            expect_true(all(c("tt", "dataid") %in% names(result$data)))
          })


# Function replace_geom_step_with_interactive()
test_that("replace_geom_step_with_interactive() converts a geom_step layer into an interactive layer." |>
            vdoc[["add_spec"]](specs$plot_rendering),
          {

            prep <- prepare_layer(ggplot2::ggplot(plot_data, ggplot2::aes(x = VISIT, y = AGE, colour = ARM)) + ggplot2::geom_step())

            result <- replace_geom_step_with_interactive(ggplot_layer = prep$layer, ggplot_obj = prep$plot, subjid_var = "USUBJID",
                                                         layer_position = 1, cols_for_tt_aggregation = prep$cols$for_tt,
                                                         cols_for_dataid_aggregation = prep$cols$for_dataid)

            expect_s3_class(result$geom, "GeomInteractiveStep")
            expect_true(all(c("tt", "dataid") %in% names(result$data)))
          })


# Function replace_geom_boxplot_with_interactive()
test_that("replace_geom_boxplot_with_interactive() converts a geom_boxplot layer into an interactive layer." |>
            vdoc[["add_spec"]](specs$plot_rendering),
          {

            prep <- prepare_layer(ggplot2::ggplot(plot_data, ggplot2::aes(x = ARM, y = AGE)) + ggplot2::geom_boxplot())

            result <- replace_geom_boxplot_with_interactive(ggplot_layer = prep$layer, ggplot_obj = prep$plot, subjid_var = "USUBJID",
                                                            layer_position = 1, cols_for_tt_aggregation = prep$cols$for_tt,
                                                            cols_for_dataid_aggregation = prep$cols$for_dataid)

            expect_s3_class(result$geom, "GeomInteractiveBoxplot")
            expect_identical(unique(result$data$dataid), c("LAYER_POS=1||ARM=A", "LAYER_POS=1||ARM=B"))
          })


# Function get_used_col_for_aes()
test_that("get_used_col_for_aes() returns the column name used in an aesthetic mapping." |>
            vdoc[["add_spec"]](specs$plot_rendering),
          {

            mapping <- ggplot2::aes(x = AGE, y = .data[["VISIT"]], colour = .data$ARM, fill = factor(SEX))

            expect_identical(get_used_col_for_aes(mapping$x), "AGE")
            expect_identical(get_used_col_for_aes(mapping$y), "VISIT")
            expect_identical(get_used_col_for_aes(mapping$colour), "ARM")
            expect_null(get_used_col_for_aes(mapping$fill)) # expressions are not supported
          })


# Function create_geom_bar_tt_and_dataid()
test_that("create_geom_bar_tt_and_dataid() adds a labelled tooltip with counts and a data id tagged with the layer position." |>
            vdoc[["add_spec"]](specs$plot_rendering),
          {

            result <- create_geom_bar_tt_and_dataid(dataset = plot_data, layer_position = 2, aggregation_vars_tt = "ARM",
                                                    aggregation_vars_dataid = c("ARM", "SEX"), stat = NULL)

            expect_identical(result$tt[1], "ARM [Treatment Arm] = A<br><br>Count: 2")
            expect_identical(result$dataid[1], "LAYER_POS=2||ARM=A|SEX=F")
          })


# Function create_geom_col_tt_and_dataid()
test_that("create_geom_col_tt_and_dataid() adds a tooltip and a data id tagged with the layer position." |>
            vdoc[["add_spec"]](specs$plot_rendering),
          {

            result <- create_geom_col_tt_and_dataid(dataset = plot_data, layer_position = 1,
                                                    aggregation_vars_tt = c("ARM", "SEX"), aggregation_vars_dataid = "ARM")

            expect_identical(result$tt[1], "ARM [Treatment Arm] = A<br>SEX = F")
            expect_identical(result$dataid[1], "LAYER_POS=1||ARM=A")
          })


# Function create_geom_point_tt_and_dataid()
test_that("create_geom_point_tt_and_dataid() adds a tooltip and uses a single data id when no aggregation column is given." |>
            vdoc[["add_spec"]](specs$plot_rendering),
          {

            result <- create_geom_point_tt_and_dataid(dataset = plot_data, layer_position = 1,
                                                      aggregation_vars_tt = c("ARM", "USUBJID"), aggregation_vars_dataid = "")

            expect_identical(result$tt[1], "ARM [Treatment Arm] = A<br>USUBJID = S1")
            expect_true(all(result$dataid == "LAYER_POS=1||only_id"))
          })


# Function create_geom_line_tt_and_dataid()
test_that("create_geom_line_tt_and_dataid() adds a tooltip and a data id tagged with the layer position." |>
            vdoc[["add_spec"]](specs$plot_rendering),
          {

            result <- create_geom_line_tt_and_dataid(dataset = plot_data, layer_position = 3,
                                                     aggregation_vars_tt = "SEX", aggregation_vars_dataid = "SEX")

            expect_identical(result$tt[1], "SEX = F")
            expect_identical(result$dataid[1], "LAYER_POS=3||SEX=F")
          })


# Function create_geom_boxplot_dataid()
test_that("create_geom_boxplot_dataid() adds a data id tagged with the layer position." |>
            vdoc[["add_spec"]](specs$plot_rendering),
          {

            result <- create_geom_boxplot_dataid(dataset = plot_data, layer_position = 3,
                                                 aggregation_vars_tt = NULL, aggregation_vars_dataid = "ARM")

            expect_identical(result$dataid, c("LAYER_POS=3||ARM=A", "LAYER_POS=3||ARM=A", "LAYER_POS=3||ARM=B", "LAYER_POS=3||ARM=B"))
            expect_false("tt" %in% names(result))
          })


# Function extract_layer_pos()
test_that("extract_layer_pos() returns the layer position stored in a data id." |>
            vdoc[["add_spec"]](specs$plot_rendering),
          {

            expect_identical(extract_layer_pos("LAYER_POS=12||ARM=A"), 12L)
            expect_identical(extract_layer_pos("LAYER_POS=1||only_id"), 1L)
          })


# Function get_layer_geom_name()
test_that("get_layer_geom_name() returns the geom name of a layer." |>
            vdoc[["add_spec"]](specs$plot_rendering),
          {

            expect_identical(get_layer_geom_name(ggplot2::geom_point()), "geom_point")
            expect_identical(get_layer_geom_name(ggplot2::geom_boxplot()), "geom_boxplot")
          })


# Function get_aggregation_vars_for_layer()
test_that("get_aggregation_vars_for_layer() returns the mapped and faceting columns, adding the subject id for points only." |>
            vdoc[["add_spec"]](specs$plot_rendering),
          {

            point_plot <- ggplot2::ggplot(plot_data, ggplot2::aes(x = ARM, y = AGE, colour = SEX)) +
              ggplot2::geom_point() +
              ggplot2::facet_wrap(ggplot2::vars(VISIT))
            point_prep <- prepare_layer(point_plot)

            expect_identical(point_prep$cols$for_tt, c("VISIT", "ARM", "AGE", "SEX", "USUBJID"))
            expect_identical(point_prep$cols$for_dataid, c("VISIT", "SEX", "USUBJID")) # x and y are not used for the data id of points

            bar_prep <- prepare_layer(ggplot2::ggplot(plot_data, ggplot2::aes(x = ARM, fill = SEX)) + ggplot2::geom_bar())

            expect_identical(bar_prep$cols$for_tt, c("ARM", "SEX"))
            expect_identical(bar_prep$cols$for_dataid, c("ARM", "SEX"))
          })
