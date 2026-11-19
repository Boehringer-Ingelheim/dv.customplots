#' Function that replaces ggplot2 layers with the corresponding ggiraph interactive layers (only for layers that are supported by the module)
#'
#' @param ggplot_obj [ggplot2] A ggplot2 plot.
#' @param subjid_var `[character(1) | NULL]` Optional subject identifier variable name used for aggregation. Only used in the replace_geom_boxplot_with_interactive function.
#'
#' @returns `[ggplot]` A ggplot2 object where supported layers are replaced by interactive layers.
substitute_with_interactive_layers <- function(ggplot_obj, subjid_var) {
   plt_build <- ggplot2::ggplot_build(ggplot_obj) # using ggplot_build() to make "computed_mapping" available
   plot_layers <- plt_build$plot$layers

   plot_layers <- lapply(seq_along(plot_layers), function(i) {
      layer <- plot_layers[[i]]
      layer_position <- i # important for drill down to know which Layer was clicked. Because per Layer (with implementend drilldown logic) and own listing will be displayed if more than 1 Element is clicked.
      geom_name <- get_layer_geom_name(layer)

      replace_function <- switch(
         geom_name,
         geom_point = replace_geom_point_with_interactive,
         geom_bar = replace_geom_bar_with_interactive,
         geom_boxplot = replace_geom_boxplot_with_interactive,
         geom_line = replace_geom_line_with_interactive,
         geom_step = replace_geom_step_with_interactive,
         geom_col = replace_geom_col_with_interactive,
         NULL
      )
      cols_for_aggregation <- get_aggregation_vars_for_layer(built_plot = plt_build$plot, built_layer = layer, subjid_var = subjid_var)
      aggregation_cols_tt <- cols_for_aggregation$for_tt
      aggregation_cols_dataid <- cols_for_aggregation$for_dataid
      if (!is.null(replace_function)) layer <- replace_function(ggplot_layer = layer,
                                                                ggplot_obj = plt_build$plot,
                                                                layer_position = layer_position,
                                                                subjid_var = subjid_var,
                                                                cols_for_tt_aggregation = aggregation_cols_tt,
                                                                cols_for_dataid_aggregation = aggregation_cols_dataid) # so that not currently selected layers can be clicked at the most "granular" level

      layer
   })
   ggplot_obj$layers <- plot_layers
   return(ggplot_obj)
}



#' Function to replace a ggplot2 geom_bar layer with a ggiraph geom_bar_interactive layer.
#'
#' @param ggplot_layer [Layer] The ggplot2 Layer to convert.
#' @param ggplot_obj [ggplot] The plot object containing that layer.
#' @param subjid_var `[character(1) | NULL]` Not used in this function.
#' @param layer_position `[numeric(1)]` Integer position of the layer within the plot.
#' @param cols_for_tt_aggregation `[character]` Columns used to assemble the tooltip text.
#' @param cols_for_dataid_aggregation `[character]` Colums used to build the values of the column "dataid".
#'
#' @returns A converted ggiraph layer.
replace_geom_bar_with_interactive <- function(ggplot_layer, ggplot_obj, subjid_var, layer_position, cols_for_tt_aggregation, cols_for_dataid_aggregation) {
   if (!inherits(ggplot_layer$geom, "GeomBar")) return(ggplot_layer)
   #print("FUNC REPLAC_goem_bar_with_interactive ")

   layer_data <- ggplot_layer$data
   plot_data <- ggplot_obj$data
   dataset <- if (!is.null(layer_data) && length(layer_data) > 0) layer_data else plot_data

   mapping <- ggplot_layer$computed_mapping
   mapping <- mapping[!names(mapping) %in% c("data_id", "tooltip")]

   inherit_aes <- ggplot_layer$inherit.aes

   dataset <- create_geom_bar_tt_and_dataid(dataset = dataset,
                                      layer_position = layer_position,
                                      aggregation_vars_tt = cols_for_tt_aggregation,
                                      aggregation_vars_dataid = cols_for_dataid_aggregation,
                                      stat = ggplot_layer$stat)


   ggiraph_layer <- ggiraph::geom_bar_interactive(
      mapping  = ggplot2::aes(data_id = .data[["dataid"]],
                     tooltip = .data[["tt"]]),
      data     = dataset,
      stat     = ggplot_layer$stat,
      position = ggplot_layer$position,
      inherit.aes = inherit_aes
   )

   ggiraph_layer$aes_params <- ggplot_layer$aes_params
   ggiraph_layer$mapping <- c(ggiraph_layer$mapping, mapping)

   return(ggiraph_layer)
}




#' Function to replace a ggplot2 geom_col layer with a ggiraph geom_col_interactive layer.
#'
#' @param ggplot_layer [Layer] The ggplot2 Layer to convert.
#' @param ggplot_obj [ggplot] The plot object containing that layer.
#' @param subjid_var `[character(1) | NULL]` Not used in this function.
#' @param layer_position `[numeric(1)]` Integer position of the layer within the plot.
#' @param cols_for_tt_aggregation `[character]` Columns used to assemble the tooltip text.
#' @param cols_for_dataid_aggregation `[character]` Colums used to build the values of the column "dataid".
#'
#' @returns A converted ggiraph layer.
replace_geom_col_with_interactive <- function(ggplot_layer, ggplot_obj, subjid_var, layer_position, cols_for_tt_aggregation, cols_for_dataid_aggregation) {
   if (!inherits(ggplot_layer$geom, "GeomBar")) return(ggplot_layer)
   #print("FUNC REPLAC_geom_col_with_interactive ")

   layer_data <- ggplot_layer$data
   plot_data <- ggplot_obj$data
   dataset <- if (!is.null(layer_data) && length(layer_data) > 0) layer_data else plot_data

   mapping <- ggplot_layer$computed_mapping
   mapping <- mapping[!names(mapping) %in% c("data_id", "tooltip")]

   inherit_aes <- ggplot_layer$inherit.aes

   dataset <- create_geom_col_tt_and_dataid(dataset = dataset,
                                            layer_position = layer_position,
                                            aggregation_vars_tt = cols_for_tt_aggregation,
                                            aggregation_vars_dataid = cols_for_dataid_aggregation)


   ggiraph_layer <- ggiraph::geom_col_interactive(
      mapping  = ggplot2::aes(data_id = .data[["dataid"]],
                     tooltip = .data[["tt"]]),
      data     = dataset,
      stat     = ggplot_layer$stat,
      position = ggplot_layer$position,
      inherit.aes = inherit_aes
   )

   ggiraph_layer$aes_params <- ggplot_layer$aes_params
   ggiraph_layer$mapping <- c(ggiraph_layer$mapping, mapping)

   return(ggiraph_layer)
}





#' Function to replace a ggplot2 geom_point layer with a ggiraph geom_point_interactive layer.
#'
#' @param ggplot_layer [Layer] The ggplot2 Layer to convert.
#' @param ggplot_obj [ggplot] The plot object containing that layer.
#' @param subjid_var `[character(1) | NULL]` Not used in this function.
#' @param layer_position `[numeric(1)]` Integer position of the layer within the plot.
#' @param cols_for_tt_aggregation `[character]` Columns used to assemble the tooltip text.
#' @param cols_for_dataid_aggregation `[character]` Colums used to build the values of the column "dataid".
#'
#' @returns A converted ggiraph layer.
replace_geom_point_with_interactive <- function(ggplot_layer, ggplot_obj, subjid_var, layer_position, cols_for_tt_aggregation, cols_for_dataid_aggregation) {
   if (!inherits(ggplot_layer$geom, "GeomPoint")) return(ggplot_layer)

   layer_data <- ggplot_layer$data
   plot_data <- ggplot_obj$data
   dataset <- if (!is.null(layer_data) && length(layer_data) > 0) layer_data else plot_data

   mapping <- ggplot_layer$computed_mapping
   mapping <- mapping[!names(mapping) %in% c("data_id", "tooltip")]
   inherit_aes <- ggplot_layer$inherit.aes

   dataset <- create_geom_point_tt_and_dataid(dataset = dataset,
                                              layer_position = layer_position,
                                              aggregation_vars_tt = cols_for_tt_aggregation,
                                              aggregation_vars_dataid = cols_for_dataid_aggregation)


   ggiraph_layer <- ggiraph::geom_point_interactive(
      mapping  = ggplot2::aes(data_id = .data[["dataid"]],
                     tooltip = .data[["tt"]]),
      data     = dataset,
      stat     = ggplot_layer$stat,
      position = ggplot_layer$position,
      inherit.aes = inherit_aes
   )
   ggiraph_layer$aes_params <- ggplot_layer$aes_params
   ggiraph_layer$mapping <- c(ggiraph_layer$mapping, mapping)
   return(ggiraph_layer)
}



#' Function to replace a ggplot2 geom_line layer with a ggiraph geom_line_interactive layer.
#'
#' @param ggplot_layer [Layer] The ggplot2 Layer to convert.
#' @param ggplot_obj [ggplot] The plot object containing that layer.
#' @param subjid_var `[character(1) | NULL]` Not used in this function.
#' @param layer_position `[numeric(1)]` Integer position of the layer within the plot.
#' @param cols_for_tt_aggregation `[character]` Columns used to assemble the tooltip text.
#' @param cols_for_dataid_aggregation `[character]` Colums used to build the values of the column "dataid".
#'
#' @returns A converted ggiraph layer.
replace_geom_line_with_interactive <- function(ggplot_layer, ggplot_obj, subjid_var, layer_position, cols_for_tt_aggregation, cols_for_dataid_aggregation) {
   #print("Func replace_geom_line_with_interactive called.")
   if (!inherits(ggplot_layer$geom, "GeomLine")) return(ggplot_layer)

   layer_data <- ggplot_layer$data
   plot_data <- ggplot_obj$data
   dataset <- if (!is.null(layer_data) && length(layer_data) > 0) layer_data else plot_data

   mapping <- ggplot_layer$computed_mapping
   inherit_aes <- ggplot_layer$inherit.aes


   dataset <- create_geom_line_tt_and_dataid(dataset = dataset,
                                             layer_position = layer_position,
                                             aggregation_vars_tt = cols_for_tt_aggregation,
                                             aggregation_vars_dataid = cols_for_dataid_aggregation)


   ggiraph_layer <- ggiraph::geom_line_interactive(
      mapping  = ggplot2::aes(data_id = .data[["dataid"]],
                     tooltip = .data[["tt"]],
                     tooltip_fill = ggplot2::after_scale(.data[["colour"]])),
      data     = dataset,
      stat     = ggplot_layer$stat,
      position = ggplot_layer$position,
      inherit.aes = inherit_aes
   )
   ggiraph_layer$aes_params <- ggplot_layer$aes_params
   ggiraph_layer$mapping <- c(ggiraph_layer$mapping, mapping)

   return(ggiraph_layer)
}


#' Function to replace a ggplot2 geom_step layer with a ggiraph geom_step_interactive layer.
#'
#' @param ggplot_layer [Layer] The ggplot2 Layer to convert.
#' @param ggplot_obj [ggplot] The plot object containing that layer.
#' @param subjid_var `[character(1) | NULL]` Not used in this function.
#' @param layer_position `[numeric(1)]` Integer position of the layer within the plot.
#' @param cols_for_tt_aggregation `[character]` Columns used to assemble the tooltip text.
#' @param cols_for_dataid_aggregation `[character]` Colums used to build the values of the column "dataid".
#'
#' @returns A converted ggiraph layer.
replace_geom_step_with_interactive <- function(ggplot_layer, ggplot_obj, subjid_var, layer_position, cols_for_tt_aggregation, cols_for_dataid_aggregation) {
   #print("Func replace_geom_step_with_interactive called.")
   if (!inherits(ggplot_layer$geom, "GeomStep")) return(ggplot_layer)

   layer_data <- ggplot_layer$data
   plot_data <- ggplot_obj$data
   dataset <- if (!is.null(layer_data) && length(layer_data) > 0) layer_data else plot_data

   mapping <- ggplot_layer$computed_mapping
   mapping <- mapping[!names(mapping) %in% c("data_id", "tooltip", "group", "tooltip_fill")]
   inherit_aes <- ggplot_layer$inherit.aes

   dataset <- create_geom_line_tt_and_dataid(dataset = dataset,
                                             layer_position = layer_position,
                                             aggregation_vars_tt = cols_for_tt_aggregation,
                                             aggregation_vars_dataid = cols_for_dataid_aggregation)

   ggiraph_layer <- ggiraph::geom_step_interactive(
      mapping  = ggplot2::aes(data_id = .data[["dataid"]],
                     tooltip = .data[["tt"]],
                     group = .data[["tt"]],
                     tooltip_fill = ggplot2::after_scale(.data[["colour"]])), # because otherwise tooltips would be transparent for lines and steps, because the color of the lines is defined by the stroke instead of fill.
                     # the girafe(use_stroke = TRUE) would work, but it then only displays the border of the tooltip in that colour.With use_fill = TRUE the tooltip_fill column is used for colouring the tooltip backgrounds.
      data     = dataset,
      stat     = ggplot_layer$stat,
      position = ggplot_layer$position,
      inherit.aes = inherit_aes
   )
   ggiraph_layer$aes_params <- ggplot_layer$aes_params
   ggiraph_layer$mapping <- c(ggiraph_layer$mapping, mapping)

   return(ggiraph_layer)
}





#' Function to replace a ggplot2 geom_boxplot layer with a ggiraph geom_boxplot_interactive layer.
#'
#' @param ggplot_layer [Layer] The ggplot2 Layer to convert.
#' @param ggplot_obj [ggplot] The plot object containing that layer.
#' @param subjid_var `[character(1) | NULL]` Not used in this function.
#' @param layer_position `[numeric(1)]` Integer position of the layer within the plot.
#' @param cols_for_tt_aggregation `[character]` Columns used to assemble the tooltip text.
#' @param cols_for_dataid_aggregation `[character]` Colums used to build the values of the column "dataid".
#'
#' @returns A converted ggiraph layer.
replace_geom_boxplot_with_interactive <- function(ggplot_layer, ggplot_obj, subjid_var, layer_position, cols_for_tt_aggregation, cols_for_dataid_aggregation) {
   if (!inherits(ggplot_layer$geom, "GeomBoxplot")) return(ggplot_layer)

   layer_data <- ggplot_layer$data
   plot_data <- ggplot_obj$data
   dataset <- if (!is.null(layer_data) && length(layer_data) > 0) layer_data else plot_data

   mapping <- ggplot_layer$computed_mapping
   mapping <- mapping[!names(mapping) %in% c("data_id", "tooltip", "group", "outlier.tooltip", "outlier.data_id")]

   inherit_aes <- ggplot_layer$inherit.aes

   dataset <- create_geom_boxplot_dataid(dataset = dataset,
                                          layer_position = layer_position,
                                          aggregation_vars_tt = NULL, # tooltip is created below for boxplots
                                          aggregation_vars_dataid = cols_for_dataid_aggregation)

   y_col <- get_used_col_for_aes(mapping[["y"]])

   cols_for_tt_aggregation <- get_columns_with_labels(dataset = dataset, columns = cols_for_tt_aggregation)
   map_aggr_vars_tt <- stats::setNames(
         lapply(names(cols_for_tt_aggregation), function(c_name) {
            c <- cols_for_tt_aggregation[[c_name]]
            rlang::expr(paste0(!!c_name, " = ", .data[[!!rlang::sym(c)]]))
         }),
         cols_for_tt_aggregation
   )



   # Build aes expression dynamically because .data[[col]] only works inside data mask, but lapply / do.call dont work inside after_stat()
   expr_list_tt <- lapply(cols_for_tt_aggregation, function(col) rlang::expr(.data[[!!col]]))
   tt_expr <- rlang::expr(paste(!!!expr_list_tt, sep = "\n"))

   ggiraph_layer <- ggiraph::geom_boxplot_interactive(
      data     = dataset,
      mapping  = ggplot2::aes(data_id = .data[["dataid"]],
                     group = interaction(!!!lapply(cols_for_tt_aggregation, function(col) dataset[[col]])), # group mustn't be created with after_stat() because the outlier.tooltip wouldn't work
                     tooltip = ggplot2::after_stat({
                       paste(
                        !!tt_expr, "\n \n",
                        "Q1: ", .data[["lower"]], "\n",
                        "Q3: ", .data[["upper"]], "\n",
                        "Median: ", .data[["middle"]]
                     )}),
                     outlier.tooltip = paste0(column_with_label_for_tt(dataset, subjid_var), " = ", .data[[subjid_var]], "\n",
                                               column_with_label_for_tt(dataset, y_col), " = ", .data[[y_col]]),
                     outlier.data_id = .data[["dataid"]],
                     !!!map_aggr_vars_tt,
                     layer_pos = paste0("LAYER_POS=", layer_position, "|")),
      extra_interactive_params = c("layer_pos", cols_for_tt_aggregation),
      position = ggplot_layer$position,
      inherit.aes = inherit_aes
   )

   ggiraph_layer$aes_params <- ggplot_layer$aes_params
   ggiraph_layer$geom_params <- ggplot_layer$geom_params
   ggiraph_layer$stat_params <- ggplot_layer$stat_params
   ggiraph_layer$mapping <- c(ggiraph_layer$mapping, mapping)


   return(ggiraph_layer)
}





# may be extended to extract more complex aes mappings, e.g. if interaction() is used for aes mapping
get_used_col_for_aes <- function(expr) {
   expr <- rlang::get_expr(expr)

   if (rlang::is_symbol(expr)) {
     return(rlang::as_name(expr))
   } else if (rlang::is_call(expr, "[[")) {
     return(rlang::as_string(expr[[3]]))
   } else if (rlang::is_call(expr, "$")) {
     return(rlang::as_name(expr[[3]]))
   } else {
     return(NULL)
   }

}



# not used.
apply_stat_for_bar_layer <- function(plot_or_layer_data, factor_cols, usubjid) {
   df <- plot_or_layer_data
   test <- df |>
      dplyr::group_by(dplyr::across(dplyr::all_of(factor_cols))) |>
      dplyr::summarise(count = dplyr::n(),
      ids = list(.data[[usubjid]]),
      .groups = "drop")

}



#' Function to create the tooltip column ("tt") and the data_id column ("dataid")
#'
#' @param dataset [data.frame] Layer or plot level dataset.
#' @param layer_position `[numeric(1)]` Integer layer position within the plot. Used to tag dataid for drilldown selection level.
#' @param aggregation_vars_tt `[character]` Columns included in the tooltip text.
#' @param aggregation_vars_dataid `[character]` Columns included in the "dataid" column.
#' @param stat `[character]` stat used by the layer. Unused in this function.
#'
#' @returns A dataset with the additional columns "tt" and "dataid"
create_geom_bar_tt_and_dataid <- function(dataset, layer_position, aggregation_vars_tt, aggregation_vars_dataid, stat) {
   #print("Func create_geom_bar_tooltip called.")

   drilldown_active <- TRUE
   dataset <- dataset |>
      dplyr::ungroup() |>
      dplyr::add_count(dplyr::across(dplyr::all_of(aggregation_vars_tt)), name = "n") |>
      dplyr::mutate(
         tt = paste0(
            do.call(
               paste,
               c(
                  dplyr::across(
                    tidyselect::all_of(aggregation_vars_tt),
                     ~ paste0(column_with_label_for_tt(dataset, dplyr::cur_column()), " = ", .x)
                  ),
                  sep = "<br>"
               )
            ),
            "<br><br>",
            paste0("Count: ", .data$n)
      ))


   if (identical(aggregation_vars_dataid, "")) {
      dataset <- dataset |> dplyr::mutate(dataid = "only_id")
   } else {
      aggregation_vars_dataid <- setdiff(aggregation_vars_dataid, "")
      dataset <- dataset |>
         dplyr::mutate(
            dataid = do.call(paste,
                              c(dplyr::across(tidyselect::all_of(aggregation_vars_dataid), ~ paste0(dplyr::cur_column(), "=", .x)), sep = "|"))
         )
   }


   if (drilldown_active) {
      dataset <- dataset |> dplyr::mutate(dataid = paste0("LAYER_POS=", layer_position, "||", .data[["dataid"]]))
   }
   return(dataset)
}














#' Function to create the tooltip column ("tt") and the data_id column ("dataid")
#'
#' @param dataset [data.frame] Layer or plot level dataset.
#' @param layer_position `[numeric(1)]`Integer layer position within the plot. Used to tag dataid for drilldown selection level.
#' @param aggregation_vars_tt `[character]` Columns included in the tooltip text.
#' @param aggregation_vars_dataid `[character]` Columns included in the "dataid" column.
#'
#' @returns A dataset with the additional columns "tt" and "dataid"
create_geom_col_tt_and_dataid <- function(dataset, layer_position, aggregation_vars_tt, aggregation_vars_dataid) {
   #print("Func create_geom_col_tt_and_dataid called.")
   drilldown_active <- TRUE

   dataset <- dataset |>
      dplyr::ungroup() |>
      dplyr::mutate(
         tt = do.call(
            paste,
            c(
               dplyr::across(
                 dplyr::all_of(aggregation_vars_tt),
                  ~ paste0(column_with_label_for_tt(dataset, dplyr::cur_column()), " = ", .x)
               ),
               sep = "<br>"
            )
         )
      )

   if (identical(aggregation_vars_dataid, "")) {
      dataset <- dataset |> dplyr::mutate(dataid = "only_id")
   } else {
      aggregation_vars_dataid <- setdiff(aggregation_vars_dataid, "")
      dataset <- dataset |>
         dplyr::mutate(
            dataid = do.call(paste,
                             c(dplyr::across(dplyr::all_of(aggregation_vars_dataid), ~ paste0(dplyr::cur_column(), "=", .x)), sep = "|"))
         )
   }


   if (drilldown_active) {
      dataset <- dataset |> dplyr::mutate(dataid = paste0("LAYER_POS=", layer_position, "||", .data[["dataid"]]))
   }

   return(dataset)
}





#' Function to create the tooltip column ("tt") and the data_id column ("dataid")
#'
#' @param dataset [data.frame] Layer or plot level dataset.
#' @param layer_position `[numeric(1)]` Integer layer position within the plot. Used to tag dataid for drilldown selection level.
#' @param aggregation_vars_tt `[character]` Columns included in the tooltip text.
#' @param aggregation_vars_dataid `[character]` Columns included in the "dataid" column.
#'
#' @returns A dataset with the additional columns "tt" and "dataid"
create_geom_point_tt_and_dataid <- function(dataset, layer_position, aggregation_vars_tt, aggregation_vars_dataid) {
   #print("Func create_geom_point_tt_and_dataid called.")
   drilldown_active <- TRUE


   dataset <- dataset |>
      dplyr::ungroup() |>
      dplyr::mutate(
         tt = do.call(
            paste,
            c(
               dplyr::across(
                 dplyr::all_of(aggregation_vars_tt),
                  ~ paste0(column_with_label_for_tt(dataset, dplyr::cur_column()), " = ", .x)
               ),
               sep = "<br>"
            )
         )
   )

   if (identical(aggregation_vars_dataid, "")) {
      dataset <- dataset |> dplyr::mutate(dataid = "only_id")
   } else {
      aggregation_vars_dataid <- setdiff(aggregation_vars_dataid, "")
      dataset <- dataset |>
         dplyr::mutate(
            dataid = do.call(paste,
                             c(dplyr::across(dplyr::all_of(aggregation_vars_dataid), ~ paste0(dplyr::cur_column(), "=", .x)), sep = "|"))
         )
   }


   if (drilldown_active) {
      dataset <- dataset |> dplyr::mutate(dataid = paste0("LAYER_POS=", layer_position, "||", .data[["dataid"]]))
   }

   return(dataset)
}



#' Function to create the tooltip column ("tt") and the data_id column ("dataid")
#'
#' @param dataset [data.frame] Layer or plot level dataset.
#' @param layer_position `[numeric(1)]` Integer layer position within the plot. Used to tag dataid for drilldown selection level.
#' @param aggregation_vars_tt `[character]` Columns included in the tooltip text.
#' @param aggregation_vars_dataid `[character]`` Columns included in the "dataid" column.
#'
#' @returns A dataset with the additional columns "tt" and "dataid"
create_geom_line_tt_and_dataid <- function(dataset, layer_position, aggregation_vars_tt, aggregation_vars_dataid) {

   #print("Func create_geom_line_tooltip called.")

   drilldown_active <- TRUE

   dataset <- dataset |>
      dplyr::ungroup() |>
      dplyr::mutate(
         tt = do.call(paste,
                      c(dplyr::across(dplyr::all_of(aggregation_vars_tt), ~ paste0(column_with_label_for_tt(dataset, dplyr::cur_column()), " = ", .x)), sep = "<br>")
         )
      )

   if (identical(aggregation_vars_dataid, "")) {
      dataset <- dataset |> dplyr::mutate(dataid = "only_id")
   } else {
      aggregation_vars_dataid <- setdiff(aggregation_vars_dataid, "")
      dataset <- dataset |>
         dplyr::mutate(
            dataid = do.call(paste,
                             c(dplyr::across(dplyr::all_of(aggregation_vars_dataid), ~ paste0(dplyr::cur_column(), "=", .x)), sep = "|"))
         )
   }

   if (drilldown_active) {

      dataset <- dataset |> dplyr::mutate(dataid = paste0("LAYER_POS=", layer_position, "||", .data[["dataid"]]))
   }
   return(dataset)
}



#' Function to create the tooltip column ("tt") and the data_id column ("dataid")
#'
#' @param dataset [data.frame] Layer or plot level dataset.
#' @param layer_position `[numeric(1)]` Integer layer position within the plot. Used to tag dataid for drilldown selection level.
#' @param aggregation_vars_tt `[character]` Columns included in the tooltip text.
#' @param aggregation_vars_dataid `[character]` Columns included in the "dataid" column.
#'
#' @returns A dataset with the ad`ditional columns "tt" and "dataid"
create_geom_boxplot_dataid  <- function(dataset, layer_position, aggregation_vars_tt, aggregation_vars_dataid) {
   #print("Func create_geom_boxplot_dataid called.")

   drilldown_active <- TRUE

   if (identical(aggregation_vars_dataid, "")) {
      dataset <- dataset |> dplyr::mutate(dataid = "only_id")
   } else {
      aggregation_vars_dataid <- setdiff(aggregation_vars_dataid, "")
      dataset <- dataset |>
         dplyr::ungroup() |>
         dplyr::mutate(
            dataid = do.call(
               paste,
               c(
                  dplyr::across(
                    dplyr::all_of(aggregation_vars_dataid),
                     ~ paste0(dplyr::cur_column(), "=", .x)
                  ),
                  sep = "|"
               )
         ))
   }

   if (drilldown_active) {
      dataset <- dataset |> dplyr::mutate(dataid = paste0("LAYER_POS=", layer_position, "||", .data[["dataid"]]))
   }
   return(dataset)
}





#' Function to extract the layer position in the plot object from the "dataid"
#'
#' @param data_id `[character(1)]` A value out of the dataid column used for ggiraph selection.
#'
#' @returns A integer containing the layer position of the selected dataid in the plot object.
extract_layer_pos <- function(data_id) {
   match <- regexpr("LAYER_POS=([0-9]+)", data_id)
   value <- regmatches(data_id, match)
   as.integer(sub("LAYER_POS=", "", value))
}




# Function to get the name of a geom_layer
get_layer_geom_name <- function(layer) {
   geom_class <- class(layer$geom)[1]
   geom_name  <- tolower(sub("^Geom", "geom_", geom_class))
   return(geom_name)
}



#' Function to extract the variables used for aggregating data in a layer.
#'
#' @param built_plot The returned object by ggplot2::ggplot_build(plot)
#' @param built_layer The layer in a built plot.
#' @param subjid_var `[character(1)]` The subject identifier variable. Used for geom_point layers.
#'
#' @returns A named list with the elements for_dataid and for_tt which both have a character vector as values that contain the aggregation variables of that layer that can be used for the tooltip and dataid.
get_aggregation_vars_for_layer <- function(built_plot, built_layer, subjid_var = NULL) {
   #print("Func get_aggregation_vars_for_layer")
   geom_name <- get_layer_geom_name(built_layer)

   aes_mapping_values_tt <- list()
   aes_mapping_values_dataid <- list()

   enable_subject_level_aggregation <- FALSE
   if (geom_name %in% c("geom_bar", "geom_interactivebar")) {
      aes_mapping_values_tt <- list(x = NULL, fill = NULL, colour = NULL)
      aes_mapping_values_dataid <- aes_mapping_values_tt
   } else if (geom_name %in% c("geom_point", "geom_interactivepoint")) {
      aes_mapping_values_tt <- list(x = NULL,
                                    y = NULL,
                                    colour = NULL,
                                    shape = NULL,
                                    size = NULL,
                                    alpha = NULL,
                                    fill = NULL)
      aes_mapping_values_dataid <- aes_mapping_values_tt[!names(aes_mapping_values_tt) %in% c("x", "y")]
      enable_subject_level_aggregation <- TRUE
   } else if (geom_name %in% c("geom_boxplot", "geom_interactiveboxplot")) {
      aes_mapping_values_tt = list(x = NULL, fill = NULL, colour = NULL)
      aes_mapping_values_dataid <- aes_mapping_values_tt
   } else if (geom_name %in% c("geom_line", "geom_interactiveline")) {
      aes_mapping_values_tt <- list(colour = NULL)
      aes_mapping_values_dataid <- aes_mapping_values_tt
   } else if (geom_name %in% c("geom_step", "geom_interactivestep")) {
      aes_mapping_values_tt <- list(colour = NULL)
      aes_mapping_values_dataid <- aes_mapping_values_tt
   } else if (geom_name %in% c("geom_col", "geom_interactivecol")) {
      aes_mapping_values_tt <- list(colour = NULL, fill = NULL, x = NULL)
      aes_mapping_values_dataid <- aes_mapping_values_tt
   }

   mapping <- built_layer$computed_mapping

   mapping <- built_layer$computed_mapping

   #print("geom_name")
   #print(geom_name)

   #print("mapping names")
   #print(names(mapping))

   #print("mapping")
   #print(mapping)

   for (param_name in names(mapping)) {
      if (!(param_name %in% names(aes_mapping_values_tt))) next # only extracting relevant parameters (the ones in aes_mapping_values)
      col_name <- get_used_col_for_aes(mapping[[param_name]])
      aes_mapping_values_tt[[param_name]] <- col_name
   }
   aes_mapping_colnames_tt <- unlist(unname(aes_mapping_values_tt)) # NULL values disappear here


   for (param_name in names(mapping)) {
      if (!(param_name %in% names(aes_mapping_values_dataid))) next # only extracting relevant parameters (the ones in aes_mapping_values)
      col_name <- get_used_col_for_aes(mapping[[param_name]])
      aes_mapping_values_dataid[[param_name]] <- col_name
   }
   aes_mapping_colnames_dataid <- unlist(unname(aes_mapping_values_dataid)) # NULL values disappear here


   faceting_vars <- names(built_plot$facet$params$facets) # only supports facet variable extraction if supplied with vars()
   faceting_vars <- dplyr::intersect(faceting_vars, names(built_plot$data))

   cols_for_aggregation_tt <- c(faceting_vars, aes_mapping_colnames_tt)
   cols_for_aggregation_dataid <- c(faceting_vars, aes_mapping_colnames_dataid)

   layer_data <- built_layer$data
   plot_data <- built_plot$data
   dataset <- if (!is.null(layer_data) && length(layer_data) > 0) layer_data else plot_data
   if (subjid_var %in% names(dataset) && enable_subject_level_aggregation) {
      cols_for_aggregation_dataid <- c(cols_for_aggregation_dataid, subjid_var)
      cols_for_aggregation_tt <- c(cols_for_aggregation_tt, subjid_var)
   }

   cols_for_aggregation_dataid <- unique(cols_for_aggregation_dataid)
   cols_for_aggregation_tt <- unique(cols_for_aggregation_tt)


   #print("cols_for_aggregation_tt")
   #print(cols_for_aggregation_tt)

   #print("cols_for_aggregation_dataid")
   #print(cols_for_aggregation_dataid)


   return(list(for_dataid = cols_for_aggregation_dataid, for_tt = cols_for_aggregation_tt))
}
