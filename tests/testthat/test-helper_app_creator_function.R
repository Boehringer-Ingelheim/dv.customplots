# Function prepare_args()
test_that("prepare_args() passes the selected datasets to the plotting function." |>
            vdoc[["add_spec"]](specs$data_handling),
          {

            plot_function <- function(dm, vs, group_var = "SEX") {
              dm
            }

            args_datasets <- list(
              dm = data.frame(id = 1),
              vs = data.frame(id = 2)
            )

            reactive_input <- list(
              group_var = function() "RACE"
            )

            result <- prepare_args(
              fun = plot_function,
              args_datasets = args_datasets,
              reactive_input = reactive_input
            )

            expect_identical(result$dm, args_datasets$dm)
            expect_identical(result$vs, args_datasets$vs)
          })


test_that("prepare_args() evaluates reactive UI values for plotting-function arguments." |>
            vdoc[["add_spec"]](specs$argument_updates),
          {

            plot_function <- function(dm, group_var = "SEX", title = "Plot") {
              dm
            }

            args_datasets <- list(
              dm = data.frame(id = 1)
            )

            reactive_input <- list(
              group_var = function() "RACE",
              title = function() "Custom title"
            )

            result <- prepare_args(
              fun = plot_function,
              args_datasets = args_datasets,
              reactive_input = reactive_input
            )

            expect_identical(result$group_var, "RACE")
            expect_identical(result$title, "Custom title")
          })

test_that("prepare_args() uses the static default values when reactive inputs are not available." |>
            vdoc[["add_spec"]](specs$ui_arguments),
          {

            plot_function <- function(dm, group_var = "SEX", title = "Default title") {
              dm
            }

            args_datasets <- list(
              dm = data.frame(id = 1)
            )

            static_input <- list(
              group_var = list(default_value = "RACE"),
              title = list(default_value = "Static title")
            )

            result <- prepare_args(
              fun = plot_function,
              args_datasets = args_datasets,
              static_input = static_input
            )

            expect_identical(result$group_var, "RACE")
            expect_identical(result$title, "Static title")
          })

test_that("prepare_args() does not replace dataset arguments with UI-derived values." |>
            vdoc[["add_spec"]](specs$data_handling),
          {

            plot_function <- function(dm, vs, group_var = "SEX") {
              dm
            }

            args_datasets <- list(
              dm = data.frame(id = 1),
              vs = data.frame(id = 2)
            )

            reactive_input <- list(
              dm = function() "should not be used",
              vs = function() "should not be used",
              group_var = function() "RACE"
            )

            result <- prepare_args(
              fun = plot_function,
              args_datasets = args_datasets,
              reactive_input = reactive_input
            )

            expect_identical(result$dm, args_datasets$dm)
            expect_identical(result$vs, args_datasets$vs)
            expect_identical(result$group_var, "RACE")
          })

test_that("prepare_args() returns only dataset arguments when the plotting function has no additional arguments." |>
            vdoc[["add_spec"]](specs$data_handling),
          {

            plot_function <- function(dm) {
              dm
            }

            args_datasets <- list(
              dm = data.frame(id = 1)
            )

            result <- prepare_args(
              fun = plot_function,
              args_datasets = args_datasets
            )

            expect_identical(result, args_datasets)
          })

# Function add_app_creator_ui()
test_that("add_app_creator_ui() returns NULL when no App Creator UI elements are configured." |>
            vdoc[["add_spec"]](specs$ui_arguments),
          {

            expect_null(add_app_creator_ui(NULL, module_id = "plots"))
            expect_null(add_app_creator_ui(character(0), module_id = "plots"))
          })

test_that("add_app_creator_ui() creates namespaced UI output placeholders for the configured elements." |>
            vdoc[["add_spec"]](specs$ui_arguments), {

              result <- add_app_creator_ui(
                app_creator_elements = c("group_var", "title"),
                module_id = "plots"
              )

              expect_length(result, 2)
              expect_type(result, "list")

              expect_s3_class(result[[1]], "shiny.tag")
              expect_s3_class(result[[2]], "shiny.tag")

              expect_match(
                as.character(result[[1]]),
                "plots-div_group_var",
                fixed = TRUE
              )

              expect_match(
                as.character(result[[2]]),
                "plots-div_title",
                fixed = TRUE
              )
            })
