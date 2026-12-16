test_that("validate_df_rows() triggers a validation error when a dataset is empty." |>
            vdoc[["add_spec"]](specs$module_structure),
          {

            local_mocked_bindings(
              freeze_with_reason = function(id, reason) NULL
            )

            dataset_list <- list(
              dm = data.frame(id = 1:3),
              vs = data.frame(id = integer(0))
            )

            expect_error(
              validate_df_rows(dataset_list),
              "No data available for the following datasets: vs"
            )

            # no error when every dataset has at least one row
            dataset_list$vs <- data.frame(id = 1L)
            expect_no_error(validate_df_rows(dataset_list))
          })


test_that("collect_empty_choice_elements() identifies elements with no available column choices." |>
            vdoc[["add_spec"]](specs$module_structure),
          {

            dataset_list <- list(
              dm = data.frame(
                id = 1:3,
                name = c("A", "B", "C")
              )
            )

            rule_based_elements <- list(
              list(
                ui_id = "group_var",
                rules = list(
                  list(
                    type = "prepared_column_selection",
                    datatype_for_col = "numeric",
                    reactive_sources = list(dataset = "dm")
                  )
                )
              )
            )

            result <- collect_empty_choice_elements(
              rule_based_elements,
              dataset_list
            )

            expect_identical(
              result,
              list(dm = "group_var")
            )
          })


test_that("collect_empty_choice_elements() respects the limit_to restriction for column choices." |>
            vdoc[["add_spec"]](specs$ui_arguments),
          {

            dataset_list <- list(
              dm = data.frame(
                id = 1:3,
                age = c(20, 30, 40),
                score = c(10, 20, 30)
              )
            )

            rule_based_elements <- list(
              list(
                ui_id = "selected_column",
                rules = list(
                  list(
                    type = "prepared_column_selection",
                    datatype_for_col = "numeric",
                    limit_to = "gender",
                    reactive_sources = list(dataset = "dm")
                  )
                )
              )
            )

            result <- collect_empty_choice_elements(
              rule_based_elements,
              dataset_list
            )

            expect_identical(
              result,
              list(dm = "selected_column")
            )
          })


test_that("collect_empty_choice_elements() identifies elements with no available level choices." |>
            vdoc[["add_spec"]](specs$module_structure),
          {

            dataset_list <- list(
              dm = data.frame(
                group = character(0)
              )
            )

            rule_based_elements <- list(
              list(
                ui_id = "group_levels",
                rules = list(
                  list(
                    type = "prepared_levels_selection",
                    static_sources = list(column = "group"),
                    reactive_sources = list(dataset = "dm")
                  )
                )
              )
            )

            result <- collect_empty_choice_elements(
              rule_based_elements,
              dataset_list
            )

            expect_identical(
              result,
              list(dm = "group_levels")
            )
          })


test_that("collect_empty_choice_elements() returns an empty list when all elements have available choices." |>
            vdoc[["add_spec"]](specs$module_structure),
          {

            dataset_list <- list(
              dm = data.frame(
                id = c(1, 2, 3),
                group = c("A", "B", "A")
              )
            )

            rule_based_elements <- list(
              list(
                ui_id = "selected_column",
                rules = list(
                  list(
                    type = "prepared_column_selection",
                    datatype_for_col = "numeric",
                    reactive_sources = list(dataset = "dm")
                  )
                )
              ),
              list(
                ui_id = "group_levels",
                rules = list(
                  list(
                    type = "prepared_levels_selection",
                    static_sources = list(column = "group"),
                    reactive_sources = list(dataset = "dm")
                  )
                )
              )
            )

            result <- collect_empty_choice_elements(
              rule_based_elements,
              dataset_list
            )

            expect_identical(result, list())
          })


test_that("build_empty_choice_messages() creates descriptive messages for datasets with empty choices." |>
            vdoc[["add_spec"]](specs$module_structure),
          {
            empty_choices <- list(
              dm = c("group_var", "colour_var"),
              vs = c("measurement_var")
            )

            result <- build_empty_choice_messages(empty_choices)

            expect_identical(
              result,
              c(
                dm = "Filters in the dataset dm or the selected study cause the following elements to lose all choices: group_var, colour_var",
                vs = "Filters in the dataset vs or the selected study cause the following elements to lose all choices: measurement_var"
              )
            )
          })
