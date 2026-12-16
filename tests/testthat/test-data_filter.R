test_that("The levels selection is updated when the global filter removes a selected level." |>
            vdoc[["add_spec"]](specs$module_manager_integration),
          {

            app <- shinytest2::AppDriver$new(app_dir = test_path("apps/filter_app"), name = "test_filter")
            app$wait_for_idle()

            expect_identical(app$get_value(input = "mod-sex_levels"), c("F", "M"))

            # global filter keeping only male subjects
            filter_json <- paste0(
              '{"filters":{"datasets_filter":{"children":[]},',
              '"subject_filter":{"children":[{"kind":"row_operation","operation":"and","children":[{',
              '"kind":"filter","dataset":"dm","operation":"select_subset","variable":"SEX","values":["M"],"include_NA":true',
              '}]}]}},"dataset_list_name":"Demo"}'
            )
            app$set_inputs(`filter-filter_state_json_input` = filter_json, allow_no_input_binding_ = TRUE, priority_ = "event")
            app$wait_for_idle()

            expect_identical(app$get_value(input = "mod-sex_levels"), "M")

            app$stop()
          })


test_that("The levels selection is updated and the plot is still shown after switching to another dataset list." |>
            vdoc[["add_spec"]](specs$module_manager_integration), {

              app <- shinytest2::AppDriver$new(app_dir = test_path("apps/filter_app"), name = "test_dataset_switch")
              app$wait_for_idle()

              expect_identical(app$get_value(input = "mod-sex_levels"), c("F", "M"))

              # "Demo 2" contains female subjects only, so the level "M" is no longer available
              app$set_inputs(selector = "Demo 2")
              app$wait_for_idle()

              expect_identical(app$get_value(input = "selector"), "Demo 2")
              expect_identical(app$get_value(input = "mod-sex_levels"), "F")
              expect_match(app$get_value(output = "mod-girafe_plot"), "<svg", fixed = TRUE)

              app$stop()
            })
