#' Function for updating App Creator UI Elements. Returns a logical value but this is deprecated,
#' the returned value is not used anymore.
#'
#' @param session `[shiny.session]` Shiny server session object.
#' @param id `[character(1)]` input ID that should be updated.
#' @param type `[character(1)]` type of the input to be updated. Either "checkbox" or "select" (deprecated as checkboxes are not updated based on other conditions anymore)
#' @param value New value to set for the input.
#' @param choices `[character]` choice vector used for select inputs.
#' @param input `[list]` current Shiny input list
#'
#' @returns A logical value. TRUE when an update was applied, otherwise FALSE
update_ui_element <- function(session, id, type, value = NULL, choices = NULL, input) {
   if (type == "checkbox") {
      shiny::updateCheckboxInput(session = session, inputId = id, value = value)
      return(TRUE)
   }

   if (type == "select") {

      if (is.null(value) || all(value == "")) {
         value <- choices[1]
         shiny::updateSelectInput(session = session, inputId = id, choices = choices, selected = value)
      } else {
         shiny::updateSelectInput(session = session, inputId = id, selected = value, choices = choices)
      }
      return(TRUE)
   }
   return(FALSE)
}




#' Creates the App Creator UI configuration from the plot function's parameters, the optional ui_args and the available datasets.
#' For each non-dataset parameter, the function determines the UI element type, its default value, label, and possible rules for deriving choices from data.
#'
#' @param plot_function `[function]` plot function, supplied by the app creator, that returns a plot object.
#' @param ui_args `[list]` A list supplied by the app creator to further specify the UI elements that are derived from the plot function.
#' @param datasets `[list]` the dataset_list provided by the dv.manager
#'
#' @returns A list of configuration for app creator inputs, including ui_id, default_value, element_type, body, and rules
#' @export
get_app_creator_ui <- function(plot_function, ui_args, datasets) {
   app_creator_ui <- list()

   params <- formals(plot_function)
   # asserting that all plot function paramaters have default values
   checkmate::assert_true(
      !any(vapply(params, rlang::is_missing, logical(1))),
      .var.name = "All parameters must have default values to be used in App Creator UI"
   )

   # Create an initial UI configuration for every plot function parameter. Logical values become checkboxes and character values become select inputs.
   # if the default value is a vector with > 1 character elements, the select input uses multiple = TRUE
   after_formals <- setNames(lapply(names(params), function(param_name) {
      data_type <- typeof(params[[param_name]])
      element_type <- NULL
      body <- NULL
      val <- params[[param_name]]
      if (data_type == "symbol") type <- "dataset"
      if (data_type == "logical") element_type <- "checkbox"
      if (data_type == "character") {
         element_type <- "select"
         body$multiple <- FALSE
      }
      if (data_type == "language") {
         element_type <- "select"
         val <- eval(val)
         body$multiple <- TRUE
      }

      list(ui_id = param_name,
           default_value = val,
           element_type = element_type,
           body = body)
   }),
   names(params))

   # check that all specified names in the ui_args by the app creator appear as a parameter name of the plot function.
   lapply(names(ui_args), function(ui_arg) {
      checkmate::assert_subset(ui_arg, setdiff(names(after_formals), names(datasets)))
   })

   # Complete the UI configuration for each non-dataset parameter by applying the ui_args and deriving data-dependent selection rules.
   for (name_arg in names(after_formals)) {
      if (name_arg %in% names(datasets)) next # skip datasets here because there will be no rules affecting them.

      rule <- NULL
      element_af <- after_formals[[name_arg]]
      ui_arg <- ui_args[[name_arg]]

      if (element_af$element_type == "select") {
         checkmate::check_subset(names(ui_arg), choices = c("label", "multiple", "choices", "limit_to", "dataset")) # all allowed further specifications that can be set for a selectInput
         def_val <- element_af$default_value

         # checking if the default value contains columnnames from one of the datasets
         df_sources <- list()
         for (df_name in names(datasets)) {
            current_df <- datasets[[df_name]]
            if (all(def_val %in% names(current_df))) {
               datatypes <- vapply(current_df[def_val], function(col) {
                  classes <- class(col)
                  class <- setdiff(classes, "ordered")
                  class
               }, character(1))

               checkmate::assert_true(length(unique(datatypes)) == 1) # asserting, that all specified columns have same datatype
               datatype <- unique(datatypes)
               df_sources[[length(df_sources) + 1L]] <- list(df_name = df_name, datatype_column = datatype)
            }
         }
         df_names <- vapply(df_sources, `[[`, character(1), "df_name")

         if (!is.null(ui_arg$dataset)) {
            # asserting that the default value is actually in the specified dataset
            error_msg <- paste0("Value ", def_val, " of ", element_af$ui_id, " not in the specified dataset ", ui_arg$dataset)
            checkmate::assert_true(ui_arg$dataset %in% df_names, .var.name = error_msg)

            # If more than one possible source exists, using the specified dataset as the source
            df_sources <- Filter(function(source) {
               identical(source$df_name, ui_arg$dataset)
            }, df_sources)
         }

         # asserting that only one dataset is a possible source
         df_names <- vapply(df_sources, `[[`, character(1), "df_name")
         error_msg <- paste0("Is a dataset out of [", paste(df_names, collapse = ", "),
                             "] for ", element_af$ui_id, " in the ui_args Parameter of the module specified like this:\n ",
                             element_af$ui_id, " = list(dataset = \"", df_names[1], "\")?")
         checkmate::assert_true(length(df_names) <= 1, .var.name = error_msg)

         is_column_selection <- ifelse(length(df_sources), TRUE, FALSE)
         # checking if the default value occurs as levels in a factor column
         col_sources <- list()
         for (df_name in names(datasets)) {
            current_df <- datasets[[df_name]]
            factor_names <- names(current_df)[sapply(current_df, function(col) is.factor(col))] # because by definition earlier, if the default_value supplied in the app creator function is of type character, then select Input will be created.
            for (col_name in factor_names) {
               if (all(def_val %in% unique(current_df[[col_name]]))) {
                  elem <- list()
                  elem$col_name <- col_name
                  elem$dataset_name <- df_name
                  col_sources <- c(col_sources, elem)
               }
            }
         }
         specified_dataset <- ui_arg[["dataset"]]
         specified_column <- ui_arg[["column"]]
         if (!is.null(specified_column)) {
            idx <- which(unlist(col_sources) == specified_column)
            col_sources <- col_sources[idx:(idx + 1)]
            col_sources
         }

         checkmate::assert_true(length(col_sources) <= 2) # assert that the default levels only appear in one column
         is_levels_selection <- ifelse(length(col_sources), TRUE, FALSE)

         if (is_levels_selection) {
            checkmate::assert_false(is_column_selection)
            rule <- list()
            rule$type <- "prepared_levels_selection"
            source_df <- col_sources$dataset_name
            source_col <- col_sources$col_name
            rule$reactive_sources$dataset <- source_df
            rule$static_sources$column <- source_col # column isn't reactive
            element_af$body$label <- paste0("Choose levels out of the column ", source_col, " in the dataset ", source_df, " for ", name_arg, ":")

         } else if (is_column_selection) {
            checkmate::assert_false(is_levels_selection)
            rule <- list()
            rule$type <- "prepared_column_selection"
            source <- df_sources[[1]]
            source_df_name <- source$df_name
            datatype <- source$datatype_column
            rule$reactive_sources$dataset <- source_df_name
            rule$datatype_for_col <- datatype
            rule$static_sources <- NULL
            element_af$body$label <- paste0("Choose ", datatype, " column out of the dataset ", source_df_name, " for ", name_arg, ":")

         } else { # so explicitly specified choices
            element_af$body$label <- paste0("Choose option for ", name_arg)
         }
         element_af$rules <- list(rule)

         if (!is.null(ui_arg$multiple)) {
            if (element_af$body$multiple == TRUE) checkmate::assert_true(ui_arg$multiple) # because when in element_af multiple is TRUE that means, that the default value was a character vector with > 1 Elements. In this case it is now allowed to set multiple to FALSE
            element_af$body$multiple <- ui_arg$multiple # if the default value is only 1 Element, element_af$body$multiple is FALSE. However in this case it should still be possible to make it a multi select.
         }

         if (!is_levels_selection && !is_column_selection) {
            error_msg <- paste0(element_af$ui_id, " must have choices.")
            checkmate::assert_true("choices" %in% names(ui_arg), .var.name = error_msg) # Choices must be specified if they arent derived from data
            checkmate::assert_false("limit_to" %in% names(ui_arg)) # dont allow limit_to for explcitly specied choices
            checkmate::assert_subset(element_af$default_value, choices = ui_arg$choices)  # assert that the specified default value is in the choices in the ui_args
            element_af$body$choices <- ui_arg$choices
            element_af$choices_from_app_creator <- TRUE
         } else {
            checkmate::assert_false("choices" %in% names(ui_arg)) # assert that choices is not in the ui_args if choices are derived dynamically
            if (!is.null(ui_arg$limit_to)) {
               checkmate::assert_subset(element_af$default_value, choices = ui_arg$limit_to)
               if (is_column_selection) {
                  datatype <- element_af$rules[[1]]$datatype_for_col
                  df_name <- element_af$rules[[1]]$reactive_sources$dataset
                  df <- datasets[[df_name]]
                  lapply(ui_arg$limit_to, function(col) checkmate::assert_true(class(df[[col]]) == datatype)) # asserting that all limit_to columns are of the same datatype as the default_value(s)
               }
               element_af$rules[[1]]$limit_to <- ui_arg$limit_to
            }
            element_af$choices_from_app_creator <- FALSE
         }
      }

      if (element_af$element_type == "checkbox") {
         checkmate::check_subset(names(ui_arg), choices = c("label")) # all allowed further specifiactions that can be set for a checkbox
         element_af$body$label <- paste0("Apply ", name_arg)
      }


      if (!is.null(ui_arg$label)) element_af$body$label <- ui_arg$label # allowing App Creator to specify "" as a label to switch it off completely if desired

      app_creator_ui[[name_arg]] <- element_af
   }

   return(app_creator_ui)
}




#' Function for creating UI Elements from the app_creator_ui list
#'
#' @param app_creator_ui `[list]` UI definition list produces by the function get_app_creator_UI.
#' @param ns [function] The namespacing function.
#' @param restoring_values `[list | NULL]` Optional values to restore previously values when bookmarking.
#'
#' @returns A list of items with "element" and "id" fields for rendering
create_ui_elements <- function(app_creator_ui, ns, restoring_values = NULL) {

   ui_elements <- lapply(app_creator_ui, function(elem) {
      id <- elem$ui_id
      label <- elem$body$label
      r_val <- restoring_values[[id]]
      restoring <- !is.null(r_val)

      val <- if (restoring) r_val else elem$default_value
      type <- elem$element_type

      args_for_call <- list(inputId = ns(id), label = label)
      ui_element <- NULL
      if (type == "select") {
         if (elem$choices_from_app_creator) {
            args_for_call <- c(args_for_call, list(choices = elem$body$choices, selected = val))
         } else {
            args_for_call <- c(args_for_call, list(choices = NULL, selected = NULL))
         }
         args_for_call <- c(args_for_call, list(multiple = elem$body$multiple, options = list(placeholder = elem$ui_id))) # adding the ui id as a placeholder so the user knows which element has what ui id if no choices are selected in a multiple select
         ui_element <- do.call(what = shiny::selectizeInput, args = args_for_call)
      } else if (type == "checkbox") {
         args_for_call <- c(args_for_call, list(value = val))
         ui_element <- do.call(what = shiny::checkboxInput, args = args_for_call)
      }

      list(element = ui_element, id = id)
   })
   return(ui_elements)
}



#' Purpose is to assing shiny UI ids (not namespaced yet) dynamically based on the type of geom in this layer and also the layer position based.
#'
#' @param layer_list [list] layer metadata containing "elements", "layer_type" and "layer_position"
#'
#' @returns A list of updated layer metadata with generated "id" values for each element and "layer_id"
assign_cosmetic_ui_ids <- function(layer_list) {
   ui_elements <- layer_list$elements
   type <- layer_list$layer_type
   position <- layer_list$layer_position

   layer_id <- paste0(type, "_", position)
   for (element_name in names(ui_elements)) {
      id <- paste0(type, "_", position, "_", element_name)
      ui_elements[[element_name]]$id <- id
   }
   res <- layer_list
   res$elements <- ui_elements
   res$layer_id <- layer_id

   return(res)
}




#' Function for creating the cosmetic UI Elements for a geom_point layer based on its capabilities
#'
#' @param layer_capabilities [list] A list that maps aesthetic names to capability metadata ("possible", "value", "layerfield", and "id")
#' @param ns [function] The namespacing function.
#'
#' @returns A list of UI element definitions for available aesthetics for a geom_point layer.
get_cosmetic_geom_point_ui <- function(layer_capabilities, ns) {
   lapply(names(layer_capabilities), function(type) {
      element <- layer_capabilities[[type]]
      ui_id <- element$id
      if (!element$possible) return(NULL)
      val <- element$value

      if (type == "size") {
         ui_elem <- shiny::numericInput(inputId = ns(ui_id), label = NULL, min = 0.1, max = 2, value = val, step = 0.1, width = "65px")
         ui_elem <- ui_element_in_div(ui_element = ui_elem, label = "Set point size: ", margin_left = "10px")
      }
      if (type == "shape") {
         ui_elem <- shiny::numericInput(inputId = ns(ui_id), label = NULL, value = val, min = 0, max = 25, step = 1, width = "65px")
         ui_elem <- ui_element_in_div(ui_element = ui_elem, label = "Set point shape: ", margin_left = "10px")
      }
      if (type == "alpha") {
         if (is.null(val) || is.na(val)) val <- 1
         ui_elem <- shiny::numericInput(inputId = ns(ui_id), label = NULL, min = 0.1, max = 1, value = val, step = 0.1, width = "65px")
         ui_elem <- ui_element_in_div(ui_element = ui_elem, label = "Set point opacity: ", margin_left = "10px")
      }
      if (type == "fill") {
         possible_choices <- unique(c(val, "grey", "red", "green", "blue", "brown", "black", "yellow"))
         ui_elem <- shiny::selectInput(inputId = ns(ui_id), label = NULL, choices = possible_choices, selected = val, width = "90px")
         ui_elem <- ui_element_in_div(ui_element = ui_elem, label = "Set Point fill: ", margin_left = "10px")
      }
      return(list(ui_elem = ui_elem, ui_id = ui_id))
   })

}



#' Function for creating the cosmetic UI Elements for a geom_text layer based on its capabilities
#'
#' @param layer_capabilities [list] A list that maps aesthetic names to capability metadata ("possible", "value", "layerfield", and "id")
#' @param ns [function] The namespacing function.
#'
#' @returns A list of UI element definitions for available aesthetics for a geom_text layer.
get_cosmetic_geom_text_ui <- function(layer_capabilities, ns) {
   lapply(names(layer_capabilities), function(type) {
      element <- layer_capabilities[[type]]

      ui_id <- element$id
      if (!element$possible) return(NULL)
      val <- element$value

      if (type == "size") {
         ui_elem <- shiny::numericInput(inputId = ns(ui_id), label = NULL, min = 1, max = 4, value = val, step = 0.1, width = "65px")
         ui_elem <- ui_element_in_div(ui_element = ui_elem, label = "Set size: ", margin_left = "10px")
      }
      if (type == "alpha") {
         if (is.null(val) || is.na(val)) val <- 1
         ui_elem <- shiny::numericInput(inputId = ns(ui_id), label = NULL, min = 0.1, max = 1, value = val, step = 0.1, width = "65px")
         ui_elem <- ui_element_in_div(ui_element = ui_elem, label = "Set opacity: ", margin_left = "10px")
      }
      if (type == "vjust") {
         if (is.null(val) || is.na(val)) val <- 1
         ui_elem <- shiny::sliderInput(inputId = ns(ui_id), label = NULL, min = -1, max = 1, value = val, step = 0.1, width = "65px")
         ui_elem <- ui_element_in_div(ui_element = ui_elem, label = "Set vertical position: ", margin_left = "10px")
      }
      if (type == "hjust") {
         if (is.null(val) || is.na(val)) val <- 1
         ui_elem <- shiny::sliderInput(inputId = ns(ui_id), label = NULL, min = -1, max = 1, value = val, step = 0.1, width = "65px")
         ui_elem <- ui_element_in_div(ui_element = ui_elem, label = "Set horizontal position: ", margin_left = "10px")
      }
      if (type == "colour") {
         possible_choices <- unique(c(val, "grey", "red", "green", "blue", "brown", "black", "yellow"))
         ui_elem <- shiny::selectInput(inputId = ns(ui_id), label = NULL, choices = possible_choices, selected = val, width = "90px")
         ui_elem <- ui_element_in_div(ui_element = ui_elem, label = "Set colour: ", margin_left = "10px")
      }
      return(list(ui_elem = ui_elem, ui_id = ui_id))
   })
}



#' Function for creating the cosmetic UI Elements for a geom_bar layer based on its capabilities
#'
#' @param layer_capabilities [list] A list that maps aesthetic names to capability metadata ("possible", "value", "layerfield", and "id")
#' @param ns [function] The namespacing function.
#'
#' @returns A list of UI element definitions for available aesthetics for a geom_bar layer.
get_cosmetic_geom_bar_ui <- function(layer_capabilities, ns) {
   lapply(names(layer_capabilities), function(type) {
      element <- layer_capabilities[[type]]

      if (!element$possible) return(NULL)

      val <- element$value
      ui_id <- element$id
      if (type == "fill") {
         possible_choices <- unique(c(val, "grey", "red", "green", "blue", "brown", "black", "yellow"))
         ui_elem <- shiny::selectInput(inputId = ns(ui_id), label = NULL, choices = possible_choices, selected = val, width = "90px")
         ui_elem <- ui_element_in_div(ui_element = ui_elem, label = "Set fill colour: ", margin_left = "10px")
      }
      if (type == "alpha") {
         if (is.null(val) || is.na(val)) val <- 1
         ui_elem <- shiny::numericInput(inputId = ns(ui_id), label = NULL, min = 0.1, max = 1, value = val, step = 0.1, width = "65px")
         ui_elem <- ui_element_in_div(ui_element = ui_elem, label = "Set opacity: ", margin_left = "10px")
      }
      if (type == "colour") {
         possible_choices <- unique(c(val, "grey", "red", "green", "blue", "brown", "black", "yellow"))
         ui_elem <- shiny::selectInput(inputId = ns(ui_id), label = NULL, choices = possible_choices, selected = val, width = "90px")
         ui_elem <- ui_element_in_div(ui_element = ui_elem, label = "Set border colour: ", margin_left = "10px")
      }
      return(list(ui_elem = ui_elem, ui_id = ui_id))
   })
}



#' Function for creating the cosmetic UI Elements for a geom_boxplot layer based on its capabilities
#'
#' @param layer_capabilities [list] A list that maps aesthetic names to capability metadata ("possible", "value", "layerfield", and "id")
#' @param ns [function] The namespacing function.
#'
#' @returns A list of UI element definitions for available aesthetics for a geom_boxplot layer.
get_cosmetic_geom_boxplot_ui <- function(layer_capabilities, ns) {
   lapply(names(layer_capabilities), function(type) {
      element <- layer_capabilities[[type]]

      if (!element$possible) return(NULL)
      val <- element$value

      ui_id <- element$id

      if (type == "fill") {
         possible_choices <- unique(c(val, "grey", "red", "green", "blue", "brown", "black", "yellow"))
         ui_elem <- shiny::selectInput(inputId = ns(ui_id), label = NULL, choices = possible_choices, selected = val, selectize = TRUE, width = "90px")
         ui_elem <- select_in_div(ui_element = ui_elem, label = "Set colour: ", margin_left = "10px")
      }

      if (type == "alpha") {
         if (is.null(val) || is.na(val)) val <- 1
         ui_elem <- shiny::numericInput(inputId = ns(ui_id), label = NULL, min = 0.1, max = 1, value = val, step = 0.1, width = "65px")
         ui_elem <- ui_element_in_div(ui_element = ui_elem, label = "Set opacity: ", margin_left = "10px")
      }

      if (type == "linetype") {
         possible_choices <- unique(c(val, "solid", "blank", "dashed", "dotted", "longdash")) # sp that the default value doesnt appear twice in choices.
         ui_elem <- shiny::selectInput(inputId = ns(ui_id), label = NULL, choices = possible_choices, selected = val, selectize = TRUE, width = "105px")
         ui_elem <- select_in_div(ui_element = ui_elem, label = "Set linetype: ", margin_left = "10px")
      }

      if (type == "linewidth") {
         if (is.null(val) || is.na(val)) val <- 1
         ui_elem <- shiny::numericInput(inputId = ns(ui_id), label = NULL, min = 0.1, max = 1, value = val, step = 0.1, width = "65px")
         ui_elem <- ui_element_in_div(ui_element = ui_elem, label = "Set linewidth: ", margin_left = "10px")
      }

      if (type == "staplewidth") {
         ui_elem <- shiny::numericInput(inputId = ns(ui_id), label = NULL, min = 0.1, max = 2, value = val, step = 0.1, width = "65px")
         ui_elem <- ui_element_in_div(ui_element = ui_elem, label = "Set whisker cap width: ", margin_left = "10px")
      }


      if (type == "outlier.size") {
         ui_elem <- shiny::numericInput(inputId = ns(ui_id), label = NULL, min = 0.1, max = 2, value = val, step = 0.1, width = "65px")
         ui_elem <- ui_element_in_div(ui_element = ui_elem, label = "Set outlier size: ", margin_left = "10px")
      }

      if (type == "outlier.colour") {
         possible_choices <- unique(c(val, "grey", "red", "green", "blue", "brown", "black", "yellow"))
         ui_elem <-  shiny::selectInput(inputId = ns(ui_id), label = NULL, choices = possible_choices, selected = val, width = "90px")
         ui_elem <- ui_element_in_div(ui_element = ui_elem, label = "Set outlier colour: ", margin_left = "10px")
      }

      if (type == "outlier.alpha") {
         if (is.null(val) || is.na(val)) val <- 1
         ui_elem <- shiny::numericInput(inputId = ns(ui_id), label = NULL, min = 0.1, max = 1, value = val, step = 0.1, width = "65px")
         ui_elem <- ui_element_in_div(ui_element = ui_elem, label = "Set outlier opacity: ", margin_left = "10px")
      }

      return(list(ui_elem = ui_elem, ui_id = ui_id))
   })
}


#' Function for creating the cosmetic UI Elements for a geom_line  layer based on its capabilities
#'
#' @param layer_capabilities [list] A list that maps aesthetic names to capability metadata ("possible", "value", "layerfield", and "id")
#' @param ns [function] The namespacing function.
#'
#' @returns A list of UI element definitions for available aesthetics for a geom_line layer.
get_cosmetic_geom_line_ui <- function(layer_capabilities, ns) {
   lapply(names(layer_capabilities), function(type) {
      element <- layer_capabilities[[type]]

      if (!element$possible) return(NULL)
      val <- element$value
      ui_id <- element$id

      if (type == "colour") {
         possible_choices <- unique(c(val, "grey", "red", "green", "blue", "brown", "black", "yellow"))
         ui_elem <- shiny::selectInput(inputId = ns(ui_id), label = NULL, choices = possible_choices, selected = val, selectize = TRUE, width = "90px")
         ui_elem <- select_in_div(ui_element = ui_elem, label = "Set line colour: ", margin_left = "10px;")
      }

      if (type == "alpha") {
         if (is.null(val) || is.na(val)) val <- 1
         ui_elem <- shiny::numericInput(inputId = ns(ui_id), label = NULL, min = 0.1, max = 1, value = val, step = 0.1, width = "65px")
         ui_elem <- ui_element_in_div(ui_element = ui_elem, label = "Set line opacity: ", margin_left = "10px;")
      }

      if (type == "linetype") {
         if (is.null(val) || is.na(val)) val <- 1
         ui_elem <- shiny::numericInput(inputId = ns(ui_id), label = NULL, min = 1, max = 6, value = val, step = 1, width = "65px")
         ui_elem <- ui_element_in_div(ui_element = ui_elem, label = "Set linetype: ", margin_left = "10px;")
      }

      if (type == "linewidth") {
         if (is.null(val) || is.na(val)) val <- 1
         ui_elem <- shiny::numericInput(inputId = ns(ui_id), label = NULL, min = 0.1, max = 1, value = val, step = 0.1, width = "65px")
         ui_elem <- ui_element_in_div(ui_element = ui_elem, label = "Set linewidth: ", margin_left = "10px;")
      }

      return(list(ui_elem = ui_elem, ui_id = ui_id))
   })
}


#' Function for creating the cosmetic UI Elements for a geom_step layer based on its capabilities
#'
#' @param layer_capabilities [list] A list that maps aesthetic names to capability metadata ("possible", "value", "layerfield", and "id")
#' @param ns [function] The namespacing function.
#'
#' @returns A list of UI element definitions for available aesthetics for a geom_step layer.
get_cosmetic_geom_step_ui <- function(layer_capabilities, ns) {
   lapply(names(layer_capabilities), function(type) {
      element <- layer_capabilities[[type]]

      if (!element$possible) return(NULL)
      val <- element$value

      ui_id <- element$id

      if (type == "colour") {
         possible_choices <- unique(c(val, "grey", "red", "green", "blue", "brown", "black", "yellow"))
         ui_elem <- shiny::selectInput(inputId = ns(ui_id), label = NULL, choices = possible_choices, selected = val, selectize = TRUE, width = "90px")
         ui_elem <- select_in_div(ui_element = ui_elem, label = "Set line colour: ", margin_left = "10px;")
      }

      if (type == "alpha") {
         if (is.null(val) || is.na(val)) val <- 1
         ui_elem <- shiny::numericInput(inputId = ns(ui_id), label = NULL, min = 0.1, max = 1, value = val, step = 0.1, width = "65px")
         ui_elem <- ui_element_in_div(ui_element = ui_elem, label = "Set line opacity: ", margin_left = "10px;")
      }

      if (type == "linetype") {
         if (is.null(val) || is.na(val)) val <- 1
         ui_elem <- shiny::numericInput(inputId = ns(ui_id), label = NULL, min = 1, max = 6, value = val, step = 1, width = "65px")
         ui_elem <- ui_element_in_div(ui_element = ui_elem, label = "Set linetype: ", margin_left = "10px;")
      }

      if (type == "linewidth") {
         if (is.null(val) || is.na(val)) val <- 1
         ui_elem <- shiny::numericInput(inputId = ns(ui_id), label = NULL, min = 0.1, max = 1, value = val, step = 0.1, width = "65px")
         ui_elem <- ui_element_in_div(ui_element = ui_elem, label = "Set linewidth: ", margin_left = "10px;")
      }

      return(list(ui_elem = ui_elem, ui_id = ui_id))
   })
}




#' Function for creating the cosmetic UI Elements for a geom_col layer based on its capabilities
#'
#' @param layer_capabilities [list] A list that maps aesthetic names to capability metadata ("possible", "value", "layerfield", and "id")
#' @param ns [function] The namespacing function.
#'
#' @returns A list of UI element definitions for available aesthetics for a geom_col layer.
get_cosmetic_geom_col_ui <- function(layer_capabilities, ns) {
   lapply(names(layer_capabilities), function(type) {
      element <- layer_capabilities[[type]]

      if (!element$possible) return(NULL)
      val <- element$value

      ui_id <- element$id
      #print(paste0("VALLL: ", val))
      if (type == "fill") {
         possible_choices <- unique(c(val, "grey", "red", "green", "blue", "brown", "black", "yellow"))
         ui_elem <- shiny::selectInput(inputId = ns(ui_id), label = NULL, choices = possible_choices, selected = val, width = "90px")
         ui_elem <- ui_element_in_div(ui_element = ui_elem, label = "Set pie fill colour: ", margin_left = "10px")
      }
      if (type == "alpha") {
         if (is.null(val) || is.na(val)) val <- 1
         ui_elem <- shiny::numericInput(inputId = ns(ui_id), label = NULL, min = 0.1, max = 1, value = val, step = 0.1, width = "65px")
         ui_elem <- ui_element_in_div(ui_element = ui_elem, label = "Set pie opacity: ", margin_left = "10px")
      }
      if (type == "colour") {
         if (is.null(val) || is.na(val)) val <- NA
         possible_choices <- unique(c(val, "grey", "red", "green", "blue", "brown", "black", "yellow"))
         ui_elem <- shiny::selectInput(inputId = ns(ui_id), label = NULL, choices = possible_choices, selected = val, width = "90px")
         ui_elem <- ui_element_in_div(ui_element = ui_elem, label = "Set pie border colour: ", margin_left = "10px")
      }
      if (type == "linetype") {
         if (is.null(val) || is.na(val)) val <- 1
         ui_elem <- shiny::numericInput(inputId = ns(ui_id), label = NULL, min = 1, max = 6, value = val, step = 1, width = "65px")
         ui_elem <- ui_element_in_div(ui_element = ui_elem, label = "Set border linetype: ", margin_left = "10px;")
      }
      if (type == "linewidth") {
         if (is.null(val) || is.na(val)) val <- 1
         ui_elem <- shiny::numericInput(inputId = ns(ui_id), label = NULL, min = 0.1, max = 1, value = val, step = 0.1, width = "65px")
         ui_elem <- ui_element_in_div(ui_element = ui_elem, label = "Set border linewidth: ", margin_left = "10px;")
      }
      return(list(ui_elem = ui_elem, ui_id = ui_id))
   })
}



#' Function to get dataset columns together with their descriptive labels
#'
#' @param dataset [data.frame] A Dataset.
#' @param columns [character] Column names to format for display
#'
#' @returns A named vector where labels are used to display the names for columns.
get_columns_with_labels <- function(dataset, columns) {

   labels <- vapply(columns, function(v) {
      lbl <- attr(dataset[[v]], "label")
      if (is.null(lbl) || is.na(lbl) || identical(lbl, "")) v else as.character(paste0(v, "  [", lbl, "]"))
   }, FUN.VALUE = character(1))

   names(columns) <- labels
   return(columns)
}



#' Function to rename dataset columns together with their descriptive labels to also show them in the drilldown table
#'
#' @param dataset [data.frame] A dataset.
#'
#' @returns A dataset with renamed columns, where the column names now also contain the descriptive labels. For the display in the drill-down table.
rename_columns_with_labels <- function(dataset) {

   new_names <- vapply(names(dataset), function(col_name) {
      lbl <- attr(dataset[[col_name]], "label")

      if (is.null(lbl) || is.na(lbl) || lbl == "") {
         col_name
      } else {
         paste0(col_name, " [", lbl, "]")
      }
   }, character(1))

   names(dataset) <- new_names
   dataset
}




#' Function for creating the part in the tooltips that shows the variable together with its descriptive column label
#'
#' @param dataset [data.frame] A dataset.
#' @param col `[character(1)]` Column name to format
#'
#' @returns A column name with label appended if available.
column_with_label_for_tt <- function(dataset, col) {
   lbl <- attr(dataset[[col]], "label")
   if (is.null(lbl) || is.na(lbl) || identical(lbl, "")) {
      col
   } else {
      paste0(col, " [", lbl, "]")
   }
}




#' Function to create a section header for the Cosmetic Settings.  (header for the supported layer cosmetic settings)
#'
#' @param layer [list] layer metadata containing "layer_type" and "layer_position".
#' @param cosmetic_ui_elements [list] cosmetic UI elements used to decide whether layer position is needed.
#'
#' @returns The header-text for the cosmetic settings section for that layer.
create_section_header <- function(layer, cosmetic_ui_elements) {
   element_layer_type <- layer$layer_type
   layer_string <- switch(
      element_layer_type,
      "geom_point" = "Scatter Plot",
      "geom_bar" = "Bar Chart",
      "geom_boxplot" = "Boxplot",
      "geom_line" = "Lineplot",
      "geom_step" = "Stepplot",
      "geom_col" = "Piechart",
      "geom_text" = "Text Elements",
      NULL
   )

   # only display layer position when needed
   count <- sum(vapply(cosmetic_ui_elements, function(x) identical(x$layer_type, element_layer_type), logical(1)))
   layer_position <- if (count > 1) paste0("(at layer position ", layer$layer_position, ")") else ""

   res <- paste0("Settings for ", layer_string, " ", layer_position)
   return(res)
}




#' Function for creating layer-cosmetic UI Elements from plot capabilties
#'
#' @param plot_capabilities [list] plot layer capabilities by geom type.
#' @param module_id `[character(1)]` A unique ID string to create a namespace.
#'
#' @returns A flat list of cosmetic UI element structures with position and type metadata
create_cosmetic_ui_elements <- function(plot_capabilities, module_id) {

   res <- lapply(names(plot_capabilities), function(layer_group_name) {
      layer_type <- layer_group_name
      layer_group <- plot_capabilities[[layer_group_name]]
      lapply(layer_group, function(layer_capabilities) {
         get_geom_ui <- switch(
            layer_type,
            geom_point = get_cosmetic_geom_point_ui,
            geom_bar = get_cosmetic_geom_bar_ui,
            geom_boxplot = get_cosmetic_geom_boxplot_ui,
            geom_line = get_cosmetic_geom_line_ui,
            geom_step = get_cosmetic_geom_step_ui,
            geom_col = get_cosmetic_geom_col_ui,
            geom_text = get_cosmetic_geom_text_ui,
            NULL
         )
         geom_ui <- get_geom_ui(layer_capabilities = layer_capabilities$elements, ns = shiny::NS(module_id))
         geom_ui <- geom_ui[vapply(geom_ui, function(elem) !is.null(elem), logical(1))] # since the get_cosmetic...ui functions return NULL if it is not possible
         list(layer_position = layer_capabilities$layer_position, layer_type = layer_capabilities$layer_type, geom_ui = geom_ui)
      })
   })
   cosmetic_ui_elements <- unlist(res, recursive = FALSE)

   return(cosmetic_ui_elements)
}



#' Function for creating faceting cosmetic UI elements
#'
#' @param faceting_capabilities [list] capabilities describing available faceting options
#' @param module_id `[character(1)]` A unique ID string to create a namespace.
#' @param old_dim_value `[numeric(1) | NULL]` Previously selected number of faceting ncol or nrow.
#' @param old_position_value `[character(1) | NULL]` Previously selected strip position.
#' @param old_labeling_choice `[character(1) | NULL]` Previously selected labeling mode.
#'
#' @returns A named list with UI elements for the faceting dimension (ncol or nrow), title position and labeling.
create_faceting_ui_elements <- function(faceting_capabilities, module_id, old_dim_value, old_position_value, old_labeling_choice) {
   ns <- shiny::NS(module_id)
   res <- list()

   n_row <- faceting_capabilities$n_row
   n_col <- faceting_capabilities$n_col
   dir <- faceting_capabilities

   if (faceting_capabilities$used_dimension == "cols") {
      ui_label <- "columns"
   } else {
      ui_label <- "rows"
   }
   max_val <- faceting_capabilities$amount_panels # maximum value that should be possible for panel colums / rows is the amounf of panels

   if (is.null(old_dim_value) || is.na(old_dim_value) || length(old_dim_value) < 1) {
      val <- faceting_capabilities$n_dimension_val
   } else if (old_dim_value > max_val) {
      val <- max_val
   } else {
      val <- old_dim_value
   }

   if (is.null(old_position_value)) pos_val <- faceting_capabilities$strip_pos
   else pos_val <- old_position_value

   dimension_elem <- shiny::numericInput(inputId = ns("faceting_dimension_n"), label = NULL, min = 1, max = max_val, value = val, step = 1, width = "65px")
   dimension_elem <- ui_element_in_div(ui_element = dimension_elem, label = paste("Set amount of faceting ", ui_label, ": "), margin_left = "10px")

   position_elem <- shiny::selectInput(inputId = ns("strip_position"), label = NULL, choices = c("top", "left", "right", "bottom"), selected = pos_val, selectize = TRUE, width = "90px")
   position_elem <- select_in_div(position_elem, label = "Facet title position: ", margin_left = "12px;", element_height = "8px")


   used_labeling <- faceting_capabilities$used_labeling
   choices_for_labeling <- names(faceting_capabilities$choices_for_labeling)

   if (is.null(old_labeling_choice)) selected_labeling <- used_labeling
   else if (old_labeling_choice %in% choices_for_labeling) selected_labeling <- old_labeling_choice
   else selected_labeling <- used_labeling


   labeling_elem <- shiny::selectInput(inputId = ns("faceting_labeling"), label = NULL, choices = choices_for_labeling, selected = selected_labeling, selectize = TRUE, width = "170px")
   # putting the UI element for facet title labelling in its own div because the choice "Variable names + values is so long"
   labeling_elem <- shiny::div(
      style = "display: flex; align-items: center; margin-top: 0px;",

      shiny::div(
        shiny::span("How should the titles appear: "),
        style = "margin-left: 12px;"
      ),

      shiny::div(
         style = "margin-top: 16px; margin-left: auto;",

         shiny::tags$style(shiny::HTML("
      .labeling-select .selectize-input {
        height: 50px !important;
        font-size: 14px !important;
        padding-top: 7px !important;
        padding-bottom: 4px !important;
        padding-left: 8px !important;
      }

      .labeling-select .selectize-control {
        margin-bottom: 0px !important;
      }
    ")),

         shiny::div(class = "labeling-select", labeling_elem)
      )
   )



   res[["dimension_elem"]] <- dimension_elem
   res[["position_elem"]] <- position_elem
   res[["labeling_elem"]] <- labeling_elem
   res
}




#' Styling function to make the UI Sections look more appealing
#'
#' @param ui_element A ui element.
#' @param label `[character(1)]` Label text shown before the element.
#' @param margin_left `[character(1)]` Left margin CSS value.
#' @param margin_top `[character(1)]` Top margin CSS value.
#' @param element_height `[character(1)]` Height styling applied to the inner input.
#'
#' @returns A styled container div.
ui_element_in_div <- function(ui_element, label, margin_left, margin_top = "0px;", element_height = "28px") {
   res <- shiny::div(
             style = paste("display: flex; align-items: center; margin-top: ", margin_top),
             shiny::div(shiny::span(label), style = paste("margin-left: ", margin_left)),
             shiny::div(style = "margin-top: 16px; margin-left: auto",

                 shiny::tags$style(shiny::HTML(paste("
                    .small-input input {
                      height: ", element_height, " !important;
                      font-size: 14px !important;
                      padding: 2px 6px !important;
                    }
                  "))),

                 shiny::div(class = "small-input", ui_element))
          )

   return(res)
}


#' Styling function to make the UI Sections look more appealing
#'
#' @param ui_element A ui element.
#' @param margin_left `[character(1)]` Left margin CSS value.
#' @param margin_top `[character(1)]` Top margin CSS value.
#'
#' @returns A styled container div.
checkbox_in_div <- function(ui_element, margin_left, margin_top = "20px;") {
   res <- shiny::div(
      style = "display: flex; align-items: center;", #margin-top: 30px;
      shiny::div(shiny::span(""), style = paste("margin-left: ", margin_left)),
      shiny::div(style = paste("margin-top: ", margin_top, " margin-left: auto"), ui_element)
   )
   return(res)
}



#' Styling function to make the UI Sections look more appealing
#'
#' @param ui_element A ui element.
#' @param margin_left `[character(1)]` Left margin CSS value.
#' @param margin_top `[character(1)]` Top margin CSS value.
#'
#' @returns A styled container div.
slider_in_div <- function(ui_element, margin_left, margin_top = "20px;") {
   res <- shiny::div(
      style = "display: flex; align-items: center;", #margin-top: 30px;
      shiny::div(shiny::span(""), style = paste("margin-left: ", margin_left)),
      shiny::div(style = paste("margin-top: ", margin_top, " margin-right: auto; width : 295px"), ui_element)
   )
   return(res)
}


#' Styling function to make the UI Sections look more appealing
#'
#' @param ui_element A ui element.
#' @param label `[character(1)]` Label text shown before the element.
#' @param margin_left `[character(1)]` Left margin CSS value.
#' @param margin_top `[character(1)]` Top margin CSS value.
#' @param element_height `[character(1)]` Height styling applied to the inner input.
#'
#' @returns A styled container div.
select_in_div <- function(ui_element, label, margin_left, margin_top = "0px;", element_height = "10px") {
   res <- shiny::div(
      style = paste("display: flex; align-items: center; margin-top: ", margin_top),
      shiny::div(shiny::span(label), style = paste("margin-left: ", margin_left)),
      shiny::div(style = "margin-top: 16px; margin-left: auto",

          shiny::tags$style(shiny::HTML(paste("
                    .small-select .selectize-input {
                      height: ", element_height, " !important;
                      font-size: 14px !important;
                      padding-top: 4.5px !important;
                      padding-bottom: 0 !important;
                      padding-left: 6px !important;

                    }
                  "))),

          shiny::div(class = "small-select", ui_element))
   )
   return(res)
}
