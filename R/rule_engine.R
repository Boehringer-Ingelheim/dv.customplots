#' Function to get the Elements of the plot function and how they depend on each other
#'
#' @param app_creator_ui [list] UI definition list produced by the function get_app_creator_UI.
#'
#' @returns A list with the elements "dependency_by_target" (named list target -> sources)
#' and dependency_by_source (named list source -> targets)
get_ui_dependencies <- function(app_creator_ui) {
   dependency_by_target <- list()
   for (element in app_creator_ui) {
      current_id <- element$ui_id
      rules <- element$rules
      if (is.null(rules)) next # skip this element if it has no ui rules

      reactive_sources <- c()
      for (i in seq_along(rules)) {
         current_rule <- rules[[i]]
         reactive_sources <- c(reactive_sources, unname(unlist(current_rule$reactive_sources)))
      }
      dependency_by_target[[current_id]] <- reactive_sources
   }

   # now inverting the list so I also have a dependency_by_source list:
   vals <- unique(unlist(dependency_by_target))
   dependency_by_source <- lapply(vals, function(v) {
                                          names(dependency_by_target)[vapply(dependency_by_target, function(y) v %in% y, logical(1))]
                           }
   )
   names(dependency_by_source) <- vals

   res <- list(dependency_by_target = dependency_by_target, dependency_by_source = dependency_by_source)
   return(res)
}








# since set_if and freeze_if rules no longer exist in the implementation, and a value can either be affected by a prepared_column_selection
# or a prepared_levels_selection and not both at the same time, this function could be combined with the check_rule() function. (That is called once in this function here)
#' Function to check if an UI elements value is still valid or if it became invalid and will change. If it became invalid, the UI Element will be updated to a valid value
#'
#' @param element `[list]` UI element definition (must contain "ui_id", "element_type" and "rules")
#' @param session `[shiny.session]` Shiny server session object.
#' @param reactive_inputs `[list]` A list with the server input and the reactive v_dataset_list.
#' @param default_value `[character(1+) | logical | NULL]` Could be either the default parameter of the plot function or the bookmarked value when opening a bookmark.
#' @param apply_updates `[logical(1)]` Determines if it is only checked if the value of an UI element has changed or if the value and choices are also updated. In the current implementation this function is always called with apply_updated = TRUE
#'
#' @returns A single logical value: `TRUE` if any applicable rule changes the UI element's value, or `FALSE` otherwise.
#' @export
evaluate_rules_for <- function(element, session, reactive_inputs, default_value, apply_updates) {
   id <- element$ui_id
   target_type <- element$element_type
   all_rules <- element$rules

   prep_col_sel <- all_rules[unlist(lapply(all_rules, function(r) r$type == "prepared_column_selection"))]
   prep_lvl_sel <- all_rules[unlist(lapply(all_rules, function(r) r$type == "prepared_levels_selection"))]
   # deprecated:
   #set_if_rule <- all_rules[unlist(lapply(all_rules, function(r) r$type == "set_if"))]
   #freeze_if_rule <- all_rules[unlist(lapply(all_rules, function(r) r$type == "freeze_if"))]

   apply_order <- c(prep_col_sel, prep_lvl_sel) #, set_if_rule, freeze_if_rule

   val_changed <- any(
      vapply(apply_order, function(rule) check_rule(target_id = id,
                                                    rule = rule,
                                                    target_type = target_type,
                                                    default_value = default_value,
                                                    session = session,
                                                    reactive_inputs = reactive_inputs,
                                                    apply_updates = apply_updates), logical(1))
   )

   return(val_changed)
}




#' Function for getting the choices of an App Creaetor UI Element with dynamically derived choices
#'
#' @param element [list] Element definition containing "rules" and "ui_id".
#' @param datasets [list] The v_dataset_list reactive.
#'
#' @returns [character] Vector of choices
get_choices_for <- function(element, datasets) {
   id <- element$ui_id
   all_rules <- element$rules
   rule <- all_rules[[1]]

   choices <- NULL
   if (rule$type == "prepared_column_selection") {
      df_name <- rule$reactive_sources$dataset
      datatype <- rule$datatype_for_col
      dataset <- datasets[[df_name]]

      choices <- names(dataset)[vapply(dataset, function(col) inherits(col, datatype), logical(1))]
      if (!is.null(rule$limit_to)) choices <- intersect(choices, rule$limit_to) # filter to the limits if supplied by the App Creator in the UI Rule

   } else if (rule$type == "prepared_levels_selection") {
      df_name <- rule$reactive_sources$dataset
      dataset <- datasets[[df_name]]
      col_name <- rule$static_sources$column
      choices <- unique(dataset[[col_name]])

      if (!is.null(rule$limit_to)) choices <- intersect(choices, rule$limit_to)
   }
   return(choices)
}




#' Disables a UI input.
#'
#' @param id `[character(1)]` Input ID to disable
#' @param reason `[character(1)]` not used.
#'
#' @returns [NULL]
freeze_with_reason <- function(id, reason) {
   shinyjs::disable(id)
   # not working because of the other tooltips "Calculation settings" and "cosmetic settings" i think.
   # shinyjs::runjs(sprintf(
   #    "$('#%s').attr('title', %s);",
   #    id,
   #    jsonlite::toJSON(reason)
   # ))
}




#' Re-enables a UI input.
#'
#' @param id `[character(1)]` Input ID to enable.
#'
#' @returns [NULL]
unfreeze <- function(id) {
   # reactive input
   shinyjs::enable(id)

   # Tooltip / Erklärung entfernen
   # shinyjs::runjs(sprintf(
   #    "$('#%s').removeAttr('title');",
   #    id
   # ))
}




#' Function to execute a rule. It depends on the rule type. Right now used for checking if a value became invalid and to update value of the UI element and its choices.
#' Optionally, it notifies the user if a previously selected is not valid anymore.
#'
#' @param target_id `[character(1)]` UI ID of the target element.
#' @param rule `[list]` Rule specification (must include "type" and "reactive_sources")
#' @param target_type `[character(1)]` Type of the target (either "select" or "checkbox")
#' @param default_value `[character(1+) | logical | NULL]` Could be either the default parameter of the plot function or the bookmarked value when opening a bookmark.
#' @param session `[shiny.session]` Shiny server session object.
#' @param reactive_inputs `[list]` A list with the server input and the reactive v_dataset_list.
#' @param apply_updates `[logical(1)]` Determines if it is only checked if the value of an UI element has changed or if the value and choices are also updated. In the current implementation this function is always called with apply_updated = TRUE
#'
#' @returns A single logical value: `TRUE` if the rule changed the target
#'   element's value, or `FALSE` otherwise.
check_rule <- function(target_id, rule, target_type, default_value, session, reactive_inputs, apply_updates) {
   dataset_list <- reactive_inputs$datasets
   server_input <- reactive_inputs$server_input
   #id <- rule$rule_id # DEPRECATED
   rule_type <- rule$type
   value_changed <- FALSE # has the value of the target changed?

   old_value <- shiny::isolate(server_input[[target_id]])

   if (!is.null(default_value)) old_value <- default_value # default value could either be the inital default of the plot function parameter or a bookmarked value when opening a bookmark

   if (rule_type == "prepared_levels_selection") {
      df_name <- rule$reactive_sources$dataset
      dataset <- dataset_list[[df_name]]
      col_name <- rule$static_sources$column
      choices <- unique(dataset[[col_name]])

      # filter to the limits if supplied by the App Creator
      if (!is.null(rule$limit_to)) choices <- intersect(choices, rule$limit_to)
      value_for_update <- NULL
      still_valid_values <- character(0)

      # determining if the value has changed and if some values are still valid for select inputs with multiple = TRUE
      if(is.null(old_value)) { # can be NULL in the following scenario: User deselects all Selections from a multiple Select. Then he uses global Filter and all possible Choices dissapear from that element. Then he changes global Filter back so that choices are available again.
         value_changed <- TRUE
         still_valid_values <- c()
      } else if(length(old_value) > 1) { # so a vector
         value_changed <- !all(old_value %in% choices)
         still_valid_values <- dplyr::intersect(old_value, choices)
         value_for_update <- default_value
      } else { # single value
         value_changed <- !(old_value %in% choices)
      }

      value_for_update <- if(value_changed) {
         if(length(still_valid_values)) still_valid_values
         else NULL # using NULL here. But this gets replaced in the update_ui_element Function with the first choice
      } else {
         old_value
      }

      # notifying App User if values are not valid anymore due to changes in the data
      if (value_changed) {
         removed_values <- dplyr::setdiff(old_value, choices)
         if (length(removed_values) > 0) {
            shiny::showNotification(
               paste("Changing levels selection because the following levels are not present in the dataset:", paste(removed_values, collapse = "; ")),
               type = "warning"
            )
         }
      }
      # updating the UI Element if this function was called with apply_updated = TRUE
      if (apply_updates) update_ui_element(session = session, id = target_id,  type = target_type, choices = choices, value = value_for_update, input = server_input)
   }


   if (rule_type == "prepared_column_selection") {
      df_name <- rule$reactive_sources$dataset
      datatype <- rule$datatype_for_col
      dataset <- dataset_list[[df_name]]
      print(datatype)
      choices <- names(dataset)[vapply(dataset, function(col) inherits(col, datatype), logical(1))]

      if (!is.null(rule$limit_to)) choices <- intersect(choices, rule$limit_to) # filter to the limits if supplied by the App Creator in the UI Rule

      value_for_update <- NULL
      still_valid_values <- character(0)

      # determining if the value has changed and if some values are still valid for select inputs with multiple = TRUE
      if(is.null(old_value)) { # can be NULL in the following scenario: User deselects all Selections from a multiple Select. Then he uses global Filter and all possible Choices dissapear from that element. Then he changes global Filter back so that choices are available again.
         value_changed <- TRUE
         still_valid_values <- c()
      } else if(length(old_value) > 1) { # vektor with length > 2 (so multiple selection)
         value_changed <- !all(old_value %in% choices)
         still_valid_values <- intersect(old_value, choices)
      } else { # with a single value
         value_changed <- !(old_value %in% choices)
      }

      value_for_update <- if(value_changed) {
         if(length(still_valid_values)) still_valid_values
         else NULL # same as above: a valid value will be selected in update_ui_element()
      } else {
         old_value
      }

      # notifying App User if a value was removed due to changes in data
      if (value_changed) {
         removed_values <- dplyr::setdiff(old_value, choices)
         if (length(removed_values) > 0) {
            shiny::showNotification(
               paste("Changing variable selection because the following variables are not present in the dataset:", paste(removed_values, collapse = "; ")),
               type = "warning"
            )
         }
      }

      choices_with_labels <- get_columns_with_labels(dataset = dataset, columns = choices) # adding the descriptive dataset column labels if possible
      # updating the ui element if this function was called with apply_updated = TRUE
      if (apply_updates) update_ui_element(session = session, id = target_id,  type = target_type, choices = choices_with_labels, value = value_for_update, input = server_input)
   }
   return(value_changed) # important to return that to know if the applied rule changed the value.
}
