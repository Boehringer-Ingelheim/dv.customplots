#' Function for validating that every dataset has at least one row
#'
#' @param dataset_list [list] the dataset_list provided by the dv.manager
#'
#' @returns triggers a Shiny validation error when any dataset is empty
validate_df_rows <- function(dataset_list) {
   dfs_empty <- vapply(dataset_list, function(df) nrow(df) == 0, logical(1))

   dont_show <- any(dfs_empty)
   if (dont_show) {
      msg <- paste(names(dfs_empty)[dfs_empty], collapse = ", ")

      freeze_with_reason(id = "dropdown_scope", reason = msg)
      shiny::validate(shiny::need(!dont_show, paste0("No data available for the following datasets: ", msg)))
   }

}



#' Function for checking if any derived UI Input element from the plot function with data derived choices has lost all of its choices
#'
#' @param rule_based_elements [list] List of plot function derived UI elements together with descriptive metadata and rules
#' @param dataset_list [list] the dataset_list provided by the dv.manager
#'
#' @returns A list that maps dataset names to character vectors of UI IDs with no remaining choices
collect_empty_choice_elements <- function(rule_based_elements, dataset_list) {
   #print("Func collect_empty_choice_elements() called.")
   result <- list()

   for (elem in rule_based_elements) {
      rule <- elem$rules[[1]]
      rule_type <- rule$type
      ui_id <- elem$ui_id
      df_name <- rule$reactive_sources$dataset
      dataset <- dataset_list[[df_name]]
      choices <- NULL

      if (rule_type == "prepared_column_selection") {
         datatype <- rule$datatype_for_col
         choices <- names(dataset)[vapply(dataset, function(col) inherits(col, datatype), logical(1))]
         if (!is.null(rule$limit_to)) choices <- intersect(choices, rule$limit_to)

      } else if (rule_type == "prepared_levels_selection") {
         col_name <- rule$static_sources$column
         choices <- unique(dataset[[col_name]])

         if (!is.null(rule$limit_to)) choices <- intersect(choices, rule$limit_to)
      }

      if (is.null(choices) || length(choices) == 0) {
         result[[df_name]] <- c(result[[df_name]], ui_id)
      }
   }

   return(result)
}



#' Function for creating message that is displayed in the UI if an element with data derived choices loses all choices
#'
#' @param empty_choices [list] A list that maps dataset names to character vectors of UI IDs with no remaining choices
#'
#' @returns Error messages for the affected datasets and UI elements
build_empty_choice_messages <- function(empty_choices) {
   vapply(names(empty_choices),
      function(dataset) {
         paste0("Filters in the dataset ", dataset, " or the selected study cause the following elements to lose all choices: ",
            paste(empty_choices[[dataset]], collapse = ", ")
         )
      }, character(1)
   )
}
