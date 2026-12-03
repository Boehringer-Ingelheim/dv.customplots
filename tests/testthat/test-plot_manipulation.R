# Function get_plot_capabilities()
test_that("get_plot_capabilities() returns the cosmetic capabilities per layer and the faceting capabilities." |>
            vdoc[["add_spec"]](specs$ui_arguments),
          {

            plot_obj <- ggplot2::ggplot(mtcars, ggplot2::aes(x = wt, y = mpg)) +
              ggplot2::geom_point(size = 3) +
              ggplot2::geom_line()

            result <- get_plot_capabilities(plot_obj)

            expect_named(result, c("layer_capabilities", "faceting"))
            expect_named(result$layer_capabilities, c("geom_point", "geom_line"))

            point_layer <- result$layer_capabilities$geom_point[[1]]
            expect_identical(point_layer$layer_position, 1)
            expect_identical(point_layer$layer_type, "geom_point")
            expect_identical(point_layer$layer_id, "geom_point_1")
            expect_identical(point_layer$elements$size$id, "geom_point_1_size")
            expect_identical(point_layer$elements$size$value, 3)

            expect_false(result$faceting$active)
          })


# Function get_faceting_capabilities()
test_that("get_faceting_capabilities() reports faceting as inactive for a plot without facet_wrap()." |>
            vdoc[["add_spec"]](specs$ui_arguments),
          {

            plot_obj <- ggplot2::ggplot(mtcars, ggplot2::aes(x = wt, y = mpg)) +
              ggplot2::geom_point()

            result <- get_faceting_capabilities(plot_obj)

            expect_false(result$active)
            expect_null(result$used_dimension)
            expect_null(result$amount_panels)
          })


test_that("get_faceting_capabilities() describes the faceting of a plot with facet_wrap()." |>
            vdoc[["add_spec"]](specs$ui_arguments),
          {

            plot_obj <- ggplot2::ggplot(mtcars, ggplot2::aes(x = wt, y = mpg)) +
              ggplot2::geom_point() +
              ggplot2::facet_wrap(~cyl)

            result <- get_faceting_capabilities(plot_obj)

            expect_true(result$active)
            expect_identical(result$amount_panels, 3L)
            # without ncol/nrow the number of columns is derived from the number of panels
            expect_identical(result$used_dimension, "cols")
            expect_identical(result$n_dimension_val, 2)
            expect_false(result$free_x)
            expect_false(result$free_y)
            expect_identical(result$used_labeling, "Only values")
            expect_named(result$choices_for_labeling, c("Only values", "Variable names + values"))
          })


# Function get_plot_layers()
test_that("get_plot_layers() groups the supported layers by geom and records their position in the plot." |>
            vdoc[["add_spec"]](specs$ui_arguments),
          {

            plot_obj <- ggplot2::ggplot(mtcars, ggplot2::aes(x = wt, y = mpg)) +
              ggplot2::geom_point() +
              ggplot2::geom_smooth(method = "lm", formula = y ~ x) +
              ggplot2::geom_point()

            result <- get_plot_layers(plot_obj)

            # geom_smooth is not supported and therefore not returned
            expect_named(result, "geom_point")
            expect_length(result$geom_point, 2)
            expect_identical(result$geom_point[[1]]$layer_position, 1)
            expect_identical(result$geom_point[[2]]$layer_position, 3)
          })


# Function inspect_geom_point_layer()
test_that("inspect_geom_point_layer() offers only aesthetics that are not mapped to a variable." |>
            vdoc[["add_spec"]](specs$ui_arguments),
          {

            plot_obj <- ggplot2::ggplot(mtcars, ggplot2::aes(x = wt, y = mpg, fill = factor(cyl))) +
              ggplot2::geom_point(ggplot2::aes(size = hp), alpha = 0.5)

            result <- inspect_geom_point_layer(geom_layer = plot_obj$layers[[1]], plot_obj = plot_obj)

            expect_named(result, c("size", "alpha", "shape", "fill"))
            expect_false(result$size$possible) # mapped in the layer
            expect_false(result$fill$possible) # mapped in the plot
            expect_true(result$alpha$possible)
            expect_identical(result$alpha$value, 0.5) # constant value set by the App Creator
            expect_true(result$shape$possible)
          })


# Function inspect_geom_text_layer()
test_that("inspect_geom_text_layer() offers only aesthetics that are not mapped to a variable." |>
            vdoc[["add_spec"]](specs$ui_arguments),
          {

            plot_obj <- ggplot2::ggplot(mtcars, ggplot2::aes(x = wt, y = mpg, label = rownames(mtcars), colour = factor(cyl))) +
              ggplot2::geom_text(size = 2)

            result <- inspect_geom_text_layer(geom_layer = plot_obj$layers[[1]], plot_obj = plot_obj)

            expect_named(result, c("alpha", "size", "colour", "vjust", "hjust"))
            expect_false(result$colour$possible)
            expect_true(result$size$possible)
            expect_identical(result$size$value, 2)
          })


# Function inspect_geom_bar_layer()
test_that("inspect_geom_bar_layer() offers only aesthetics that are not mapped to a variable." |>
            vdoc[["add_spec"]](specs$ui_arguments),
          {

            plot_obj <- ggplot2::ggplot(mtcars, ggplot2::aes(x = factor(cyl), fill = factor(gear))) +
              ggplot2::geom_bar(alpha = 0.7)

            result <- inspect_geom_bar_layer(geom_layer = plot_obj$layers[[1]], plot_obj = plot_obj)

            expect_named(result, c("alpha", "fill", "colour"))
            expect_false(result$fill$possible)
            expect_true(result$alpha$possible)
            expect_identical(result$alpha$value, 0.7)
            expect_true(result$colour$possible)
          })


# Function inspect_geom_boxplot_layer()
test_that("inspect_geom_boxplot_layer() returns aesthetics and geom parameters, without outlier colour when colour is mapped." |>
            vdoc[["add_spec"]](specs$ui_arguments),
          {

            plot_obj <- ggplot2::ggplot(mtcars, ggplot2::aes(x = factor(cyl), y = mpg, colour = factor(am))) +
              ggplot2::geom_boxplot()

            result <- inspect_geom_boxplot_layer(geom_layer = plot_obj$layers[[1]], plot_obj = plot_obj)

            expect_named(result, c("alpha", "fill", "linetype", "linewidth",
                                   "staplewidth", "outlier.size", "outlier.colour", "outlier.alpha"))
            expect_identical(result$outlier.size$layerfield, "geom_params")
            expect_true(result$outlier.size$possible)
            expect_false(result$outlier.colour$possible) # colour of the boxes is mapped
          })


# Function inspect_geom_line_layer()
test_that("inspect_geom_line_layer() offers only aesthetics that are not mapped to a variable." |>
            vdoc[["add_spec"]](specs$ui_arguments),
          {

            plot_obj <- ggplot2::ggplot(mtcars, ggplot2::aes(x = wt, y = mpg, colour = factor(cyl))) +
              ggplot2::geom_line(linetype = "dashed")

            result <- inspect_geom_line_layer(geom_layer = plot_obj$layers[[1]], plot_obj = plot_obj)

            expect_named(result, c("alpha", "linetype", "linewidth", "colour"))
            expect_false(result$colour$possible)
            expect_identical(result$linetype$value, "dashed")
          })


# Function inspect_geom_step_layer()
test_that("inspect_geom_step_layer() offers only aesthetics that are not mapped to a variable." |>
            vdoc[["add_spec"]](specs$ui_arguments),
          {

            plot_obj <- ggplot2::ggplot(mtcars, ggplot2::aes(x = wt, y = mpg, linetype = factor(cyl))) +
              ggplot2::geom_step(linewidth = 2)

            result <- inspect_geom_step_layer(geom_layer = plot_obj$layers[[1]], plot_obj = plot_obj)

            expect_named(result, c("alpha", "linetype", "linewidth", "colour"))
            expect_false(result$linetype$possible)
            expect_identical(result$linewidth$value, 2)
          })


# Function inspect_geom_col_layer()
test_that("inspect_geom_col_layer() disables outline settings when the columns have no outline colour." |>
            vdoc[["add_spec"]](specs$ui_arguments),
          {

            plot_data <- data.frame(group = c("A", "B"), value = c(1, 2))

            plot_no_outline <- ggplot2::ggplot(plot_data, ggplot2::aes(x = group, y = value)) +
              ggplot2::geom_col()
            result_no_outline <- inspect_geom_col_layer(geom_layer = plot_no_outline$layers[[1]], plot_obj = plot_no_outline)

            expect_false(result_no_outline$colour$possible)
            expect_false(result_no_outline$linetype$possible)
            expect_false(result_no_outline$linewidth$possible)

            plot_outline <- ggplot2::ggplot(plot_data, ggplot2::aes(x = group, y = value)) +
              ggplot2::geom_col(colour = "black")
            result_outline <- inspect_geom_col_layer(geom_layer = plot_outline$layers[[1]], plot_obj = plot_outline)

            expect_true(result_outline$colour$possible)
            expect_identical(result_outline$colour$value, "black")
            expect_true(result_outline$linetype$possible)
            expect_true(result_outline$linewidth$possible)
          })


# Function remove_value_field()
test_that("remove_value_field() removes the value fields at every level of a capability list." |>
            vdoc[["add_spec"]](specs$argument_updates),
          {

            capabilities <- list(
              layer_position = 1,
              elements = list(
                size = list(possible = TRUE, value = 3, layerfield = "aes_params"),
                alpha = list(possible = FALSE, value = NULL, layerfield = "aes_params")
              )
            )

            result <- remove_value_field(capabilities)

            expected <- list(
              layer_position = 1,
              elements = list(
                size = list(possible = TRUE, layerfield = "aes_params"),
                alpha = list(possible = FALSE, layerfield = "aes_params")
              )
            )
            expect_identical(result, expected)
          })


# Function find_unchanged_layers()
test_that("find_unchanged_layers() returns the previous layers whose capabilities did not change, ignoring values." |>
            vdoc[["add_spec"]](specs$argument_updates),
          {

            before <- list(geom_point = list(
              list(layer_position = 1, elements = list(size = list(possible = TRUE, value = 3))),
              list(layer_position = 2, elements = list(size = list(possible = TRUE, value = 3)))
            ))
            after <- list(geom_point = list(
              list(layer_position = 1, elements = list(size = list(possible = TRUE, value = 5))),  # only the value changed
              list(layer_position = 2, elements = list(size = list(possible = FALSE, value = 3)))  # capability changed
            ))

            result <- find_unchanged_layers(before = before, after = after)

            expect_identical(result, list(geom_point = list(before$geom_point[[1]])))
          })


# Function replace_layers_by_position()
test_that("replace_layers_by_position() replaces the layers that share the same layer position." |>
            vdoc[["add_spec"]](specs$argument_updates),
          {

            capabilities <- list(geom_point = list(
              list(layer_position = 1, elements = list(size = list(value = 1))),
              list(layer_position = 2, elements = list(size = list(value = 1)))
            ))
            replacement_layers <- list(geom_point = list(
              list(layer_position = 2, elements = list(size = list(value = 4)))
            ))

            result <- replace_layers_by_position(capabilities = capabilities, replacement_layers = replacement_layers)

            expect_identical(result$geom_point[[1]], capabilities$geom_point[[1]])
            expect_identical(result$geom_point[[2]], replacement_layers$geom_point[[1]])
          })


# Function has_boxplot_without_outliers()
test_that("has_boxplot_without_outliers() detects a boxplot layer with outliers = FALSE." |>
            vdoc[["add_spec"]](specs$plot_rendering),
          {

            plot_base <- ggplot2::ggplot(mtcars, ggplot2::aes(x = factor(cyl), y = mpg))

            expect_true(has_boxplot_without_outliers(plot_base + ggplot2::geom_boxplot(outliers = FALSE)))
            expect_false(has_boxplot_without_outliers(plot_base + ggplot2::geom_boxplot()))
            expect_false(has_boxplot_without_outliers(plot_base + ggplot2::geom_point()))
          })


# Function nice_step()
test_that("nice_step() rounds a tick interval up to 1, 2, 5 or 10 times a power of ten." |>
            vdoc[["add_spec"]](specs$ui_arguments),
          {

            expect_identical(nice_step(0.3), 0.5)
            expect_identical(nice_step(1.5), 2)
            expect_identical(nice_step(7), 10)
            expect_identical(nice_step(40), 50)
            expect_identical(nice_step(0), NA_real_)
            expect_identical(nice_step(Inf), NA_real_)
          })
