test_that("get_ui_dependencies() identifies dependencies between UI elements." |>
            vdoc[["add_spec"]](specs$module_structure),
          {

            app_creator_ui <- list(
              list(
                ui_id = "group_var",
                rules = list(
                  list(
                    type = "prepared_column_selection",
                    reactive_sources = list(dataset = "dm")
                  )
                )
              ),
              list(
                ui_id = "colour_var",
                rules = list(
                  list(
                    type = "prepared_levels_selection",
                    reactive_sources = list(dataset = "dm", column = "group_var")
                  )
                )
              )
            )

            result <- get_ui_dependencies(app_creator_ui)

            expect_identical(
              result$dependency_by_target,
              list(
                group_var = "dm",
                colour_var = c("dm", "group_var")
              )
            )

            expect_identical(
              result$dependency_by_source,
              list(
                dm = c("group_var", "colour_var"),
                group_var = "colour_var"
              )
            )
          })


test_that("get_ui_dependencies() ignores elements without reactive rules." |>
            vdoc[["add_spec"]](specs$module_structure),
          {

            app_creator_ui <- list(
              list(
                ui_id = "group_var",
                rules = NULL
              ),
              list(
                ui_id = "colour_var",
                rules = list(
                  list(
                    type = "prepared_column_selection",
                    reactive_sources = list(dataset = "dm")
                  )
                )
              )
            )

            result <- get_ui_dependencies(app_creator_ui)

            expect_identical(
              result$dependency_by_target,
              list(colour_var = "dm")
            )

            expect_identical(
              result$dependency_by_source,
              list(dm = "colour_var")
            )
          })


test_that("get_choices_for() returns dataset columns matching the requested datatype." |>
            vdoc[["add_spec"]](specs$ui_arguments),
          {

            dataset_list <- list(
              dm = data.frame(
                id = c(1, 2, 3),
                age = c(20, 30, 40),
                group = c("A", "B", "A")
              )
            )

            element <- list(
              ui_id = "selected_column",
              rules = list(
                list(
                  type = "prepared_column_selection",
                  datatype_for_col = "numeric",
                  reactive_sources = list(dataset = "dm")
                )
              )
            )

            result <- get_choices_for(element, dataset_list)

            expect_identical(result, c("id", "age"))
          })


test_that("get_choices_for() respects the limit_to restriction for column choices." |>
            vdoc[["add_spec"]](specs$ui_arguments),
          {

            dataset_list <- list(
              dm = data.frame(
                id = 1:3,
                age = c(20, 30, 40),
                score = c(10, 20, 30)
              )
            )

            element <- list(
              ui_id = "selected_column",
              rules = list(
                list(
                  type = "prepared_column_selection",
                  datatype_for_col = "numeric",
                  limit_to = "age",
                  reactive_sources = list(dataset = "dm")
                )
              )
            )

            result <- get_choices_for(element, dataset_list)

            expect_identical(result, "age")
          })


test_that("get_choices_for() returns the available unique levels of a dataset column." |>
            vdoc[["add_spec"]](specs$ui_arguments),
          {

            dataset_list <- list(
              dm = data.frame(
                group = c("A", "B", "A", "C")
              )
            )

            element <- list(
              ui_id = "group_levels",
              rules = list(
                list(
                  type = "prepared_levels_selection",
                  static_sources = list(column = "group"),
                  reactive_sources = list(dataset = "dm")
                )
              )
            )

            result <- get_choices_for(element, dataset_list)

            expect_identical(result, c("A", "B", "C"))
          })


test_that("get_choices_for() respects the limit_to restriction for level choices." |>
            vdoc[["add_spec"]](specs$ui_arguments),
          {

            dataset_list <- list(
              dm = data.frame(
                group = c("A", "B", "A", "C")
              )
            )

            element <- list(
              ui_id = "group_levels",
              rules = list(
                list(
                  type = "prepared_levels_selection",
                  static_sources = list(column = "group"),
                  reactive_sources = list(dataset = "dm"),
                  limit_to = c("A", "C")
                )
              )
            )

            result <- get_choices_for(element, dataset_list)

            expect_identical(result, c("A", "C"))
          })


test_that("check_rule() returns FALSE when the selected levels are still available." |>
            vdoc[["add_spec"]](specs$argument_updates),
          {

            dataset_list <- list(
              dm = data.frame(
                group = c("A", "B", "C")
              )
            )

            rule <- list(
              type = "prepared_levels_selection",
              static_sources = list(column = "group"),
              reactive_sources = list(dataset = "dm")
            )

            reactive_inputs <- list(
              datasets = dataset_list,
              server_input = list(group_levels = "B")
            )

            result <- check_rule(
              target_id = "group_levels",
              rule = rule,
              target_type = "select",
              default_value = NULL,
              session = NULL,
              reactive_inputs = reactive_inputs,
              apply_updates = FALSE
            )

            expect_false(result)
          })


test_that("check_rule() returns TRUE when the selected levels are no longer available." |>
            vdoc[["add_spec"]](specs$argument_updates),
          {

            # check_rule() notifies the App User about removed levels; stubbed because there is no Shiny session here
            local_mocked_bindings(showNotification = function(...) NULL, .package = "shiny")

            dataset_list <- list(
              dm = data.frame(
                group = c("A", "C")
              )
            )

            rule <- list(
              type = "prepared_levels_selection",
              static_sources = list(column = "group"),
              reactive_sources = list(dataset = "dm")
            )

            reactive_inputs <- list(
              datasets = dataset_list,
              server_input = list(group_levels = "B")
            )

            result <- check_rule(
              target_id = "group_levels",
              rule = rule,
              target_type = "select",
              default_value = NULL,
              session = NULL,
              reactive_inputs = reactive_inputs,
              apply_updates = FALSE
            )

            expect_true(result)
          })


# Function evaluate_rules_for()
test_that("evaluate_rules_for() reports whether a rule invalidates the current value of a UI element." |>
            vdoc[["add_spec"]](specs$argument_updates),
          {

            local_mocked_bindings(showNotification = function(...) NULL, .package = "shiny")

            element <- list(
              ui_id = "group_levels",
              element_type = "select",
              rules = list(
                list(
                  type = "prepared_levels_selection",
                  static_sources = list(column = "group"),
                  reactive_sources = list(dataset = "dm")
                )
              )
            )

            dataset_list <- list(dm = data.frame(group = c("A", "C")))

            # value still available -> FALSE
            result_valid <- evaluate_rules_for(
              element = element,
              session = NULL,
              reactive_inputs = list(datasets = dataset_list, server_input = list(group_levels = "A")),
              default_value = NULL,
              apply_updates = FALSE
            )
            expect_false(result_valid)

            # value no longer available -> TRUE
            result_invalid <- evaluate_rules_for(
              element = element,
              session = NULL,
              reactive_inputs = list(datasets = dataset_list, server_input = list(group_levels = "B")),
              default_value = NULL,
              apply_updates = FALSE
            )
            expect_true(result_invalid)
          })
