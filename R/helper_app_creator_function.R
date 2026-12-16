#' Prepare argument list for calling the plot function
#'
#' @param fun `[function]` plot function, supplied by the app creator, that returns
#' a plot object.
#' @param args_datasets `[list]` the dataset_list from the dv.manager
#' @param reactive_input `[list | NULL]` list of the reactives derived from the plot function parameters, if available.
#' @param static_input static input defaults (defaults from the plot function parameters) for the initial creation of the plot object when the UI elements don't exist yet.
#'
#' @returns A list of arguments ready to be passed to the plot function using `do.call()`.
#' @keywords internal
prepare_args <- function(fun, args_datasets, reactive_input = NULL, static_input = NULL) {
  formal_args <- formals(fun)
  ui_element_args <- formal_args[!names(formal_args) %in% names(args_datasets)]
  reason <- ""
  if (is.null(reactive_input)) reason <- "to create the default Plot."
  else reason <- "to create the dynamic plot."
  # abc print(paste0("Func prepare_args() called ", reason))

  args_list <- list() # the list that will be returned and used in do.call()
  args_list <- c(args_list, args_datasets) # because args_datasets should be already a named list.

  # use the IDs of the UI elements as the names for the other arguments
  if (!is.null(ui_element_args)) {
    ids <- names(ui_element_args)

    if (!is.null(reactive_input)) {
      values <- lapply(ids, function(id) reactive_input[[id]]())
    } else {
      values <- lapply(ids, function(id) static_input[[id]]$default_value)
    }

    input_args <- stats::setNames(values, ids)
    args_list <- c(args_list, input_args)
  }

  return(args_list)
}



#' Function that adds placeholders for UI inputs derived from plot function into the App Creator UI section
#'
#' @param app_creator_elements `[character]` vector of UI IDs to wrap in output placeholders
#' @param module_id `[character(1)]` A unique ID string to create a namespace.
#'
#' @returns list of shiny UI outputs or `NULL` if no elements are provided
#' @keywords internal
add_app_creator_ui <- function(app_creator_elements, module_id) {
  ns <- shiny::NS(module_id)
  if (is.null(app_creator_elements) || length(app_creator_elements) == 0) {
    return(NULL)
  }

  elems <- lapply(app_creator_elements, function(id) {
    id <- paste0("div_", id)
    shiny::uiOutput(ns(id))
  })

  return(elems)
}
