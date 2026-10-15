#' Function for analyzing the plot capabilities to determine which cosmetic settings should be available.
#' For the plot layers and also for faceting
#'
#' @param ggplot_obj [ggplot] A ggplot2 plot to inspect.
#'
#' @returns A list with "layer_capabilities" (list by geom type) and "faceting_capabilities".
get_plot_capabilities <- function(ggplot_obj) {
   print("Func plot_capabilities() called.")
   layers <- get_plot_layers(ggplot_obj = ggplot_obj)

   layer_capabilities <- lapply(layers, function(layer_group) { # layer group because get_plot_layers returns a list with the layers grouped after their type
      geom_name <- layer_group[[1]]$name
      # only analyzing supported layers
      use_inspect_function <- switch(
         geom_name,
         geom_point = inspect_geom_point_layer,
         geom_bar = inspect_geom_bar_layer,
         geom_boxplot = inspect_geom_boxplot_layer,
         geom_line = inspect_geom_line_layer,
         geom_step = inspect_geom_step_layer,
         geom_col = inspect_geom_col_layer,
         geom_text = inspect_geom_text_layer,
         NULL
      )
      if(is.null(use_inspect_function)) return(NULL)
      res <- lapply(layer_group, function(layer) {
         uis <- use_inspect_function(geom_layer = layer$layer, plot_obj = ggplot_obj)
         per_layer <- list(elements = uis, layer_position = layer$layer_position, layer_type = geom_name)
         per_layer <- assign_cosmetic_ui_ids(per_layer)
      })

   })

   faceting_capabilities <- get_faceting_capabilities(ggplot_obj)

   res <- list(layer_capabilities = layer_capabilities, faceting = faceting_capabilities)
   return(res)
}



#' Function for analyizing faceting capabilities.
#'
#' @param ggplot_obj [ggplot] A ggplot2 plot to inspect.
#'
#' @returns A named list including "active", "used_dimensions", "n_dimension_val", "free_x", "free_y", "vars", "amount_panels", "strip_pos", "choices_for_labeling", "used_labeling"
get_faceting_capabilities <- function(ggplot_obj) {
   faceting_active <- FALSE
   used_dimension <- NULL
   n_dimension_val <- NULL
   vars <- NULL
   both_specified <- FALSE
   free_y <- FALSE
   free_x <- FALSE
   amount_panels <- NULL
   faceting_vars <- NULL
   strip_position <- NULL
   used_labeling <- NULL
   choices_for_labeling <- NULL
   app_creator_labeller_name <- NULL

   # only facet wrap is supported at the moment. Could be extended to facet grid
   if (!is.null(ggplot_obj$facet$params) && length(ggplot_obj$facet$params) > 0 && "FacetWrap" %in% class(ggplot_obj$facet)) {
      faceting_active <- TRUE

      gg_built <- ggplot2::ggplot_build(ggplot_obj)
      amount_panels <- length(gg_built$layout$layout$PANEL)

      dir <- ggplot_obj$facet$params$dir
      n_col <- ggplot_obj$facet$params$ncol
      n_row <- ggplot_obj$facet$params$nrow

      n_col_exists <- !is.null(n_col) && length(n_col) > 0
      n_row_exists <- !is.null(n_row) && length(n_row) > 0

      if (n_col_exists && !n_row_exists) {
         if (dir == "h") used_dimension <- "cols"
         else used_dimension <- "rows"
         n_dimension_val <- n_col
      }
      else if (n_row_exists && !n_col_exists) {
         if (dir == "h") used_dimension <- "rows"
         else used_dimension <- "cols"
         n_dimension_val <- n_row
      } else if (n_row_exists && n_col_exists) { # if dir is set to "v" then the nrow actually specify the amount of displayed columns in the panel and vice versa
         used_dimension <- "cols"
         n_dimension_val <- if(dir == "h") n_col else n_row
      } else {
         used_dimension <- "cols"
         n_dimension_val <- ceiling(sqrt(amount_panels))
      }

      free_y <- ggplot_obj$facet$params$free$y # important to know because when the scales are free, the UI Element for specifiyng the axis tick intervals aren't available
      free_x <- ggplot_obj$facet$params$free$x
      faceting_vars <- names(ggplot_obj$facet$params)
      strip_position <- ggplot_obj$facet$params$strip.position

      label_function <- ggplot_obj$facet$params$labeller
      if (identical(label_function, ggplot2::label_value)) app_creator_labeller_name <- "Only values"
      else if (identical(label_function, ggplot2::label_both)) app_creator_labeller_name <- "Variable names + values"
      else app_creator_labeller_name <- "default"

      choices_for_labeling <- list()
      choices_for_labeling[[app_creator_labeller_name]] <- label_function
      choices_for_labeling[["Only values"]] <- ggplot2::label_value
      choices_for_labeling[["Variable names + values"]] <- ggplot2::label_both

   }

   return(list(active = faceting_active,
               dir = dir,
               used_dimension = used_dimension,
               n_dimension_val = n_dimension_val,
               free_y = free_y,
               free_x = free_x,
               vars = faceting_vars,
               amount_panels = amount_panels,
               strip_pos = strip_position,
               choices_for_labeling = choices_for_labeling,
               used_labeling = app_creator_labeller_name))
}



#' Function that takes in a ggplot2 Object and returns a named list of supported layers contained in the plot
#'
#' @param ggplot_obj [ggplot] A ggplot2 plot object.
#'
#' @returns A named list of supported layers contained in the plot.
get_plot_layers <- function(ggplot_obj) {
   print("Func get_plot_layers() called.")
   layers_list <- list(geom_point = list(),
                       geom_bar = list(),
                       geom_col = list(),
                       geom_boxplot = list(),
                       geom_line = list(),
                       geom_step = list(),
                       geom_text = list()) # could be extended here
   plot_layers <- ggplot_obj$layers

   layer_position <- 0 # important to identify the layer when exchanging layers
   for (layer in plot_layers) {
      layer_position <- layer_position + 1
      geom_class <- class(layer$geom)[1]
      geom_name  <- tolower(sub("^Geom", "geom_", geom_class))

      if (geom_name %in% names(layers_list)) {
         layers_list[[geom_name]] <- c(layers_list[[geom_name]], list(list(layer = layer, name = geom_name, layer_position = layer_position)))
      }
   }
   layers <- layers_list[lengths(layers_list) > 0]
   return(layers)
}







#' Function for inspecting a geom_point layer to determine which cosmetic settings should be available for that layer.
#'
#' @param geom_layer [Layer] ggüöpt2 layer object
#' @param plot_obj [ggplot] A ggplot2 plot object to consider plot-level mappings.
#'
#' @returns a named list where the list names correspond to different aesthetics.
#' each list element itself is a named list with the values "possible" to determine if a cosmetic UI Element should be generated for that element;
#' value which corresponds to the contanst value speficified by the app creator. If a value wasnt specified, it corresponds to the ggplot2 default;
#' layerfield to indicate if this list element correspond to an aesthetic (for geom_point layer every list element corresponds to aesthetic parameters but for boxplots geom params are additionaly analyzed)
inspect_geom_point_layer <- function(geom_layer, plot_obj) {
   print("Func inspect_geom_point_layer() called")
   # the order of aesthetics in the list below determines the order of the generated UI Elements
   res <- list(size = list(possible = FALSE, value = NULL, layerfield = "aes_params"),
               alpha = list(possible = FALSE, value = NULL, layerfield = "aes_params"),
               shape = list(possible = FALSE, value = NULL, layerfield = "aes_params"),
               fill = list(possible = FALSE, value = NULL, layerfield = "aes_params")
               #, colour = list(possible = FALSE, value = NULL)
               # ...possible more options / aesthetics?
               )

   layer_mapping <- geom_layer$mapping
   plot_mapping <- plot_obj$mapping
   mapped_aesthetics <- c()
   if(!(is.null(layer_mapping) || length(layer_mapping) < 1)) {
      mapped_aesthetics <- c(mapped_aesthetics, names(layer_mapping))
   }
   if(!(is.null(plot_mapping) || length(plot_mapping) < 1)) {
      mapped_aesthetics <- c(mapped_aesthetics, names(plot_mapping))
   }
   mapped_aesthetics <- unique(mapped_aesthetics)

   # if an aesthetic is mapped to a dataset variable, possible should be FALSE (i.e. a cosmetic UI Element should not be generated for that aesthetic)
   for(aes_name in names(res)) {
      if(!aes_name %in% mapped_aesthetics) {
         res[[aes_name]]$possible <- TRUE
         val <- ggplot2::get_geom_defaults(geom_layer)[[aes_name]] # the get_geom_defaults() also returns the specified value by the App Creator (in case there was one specified)
         if (is.null(val) || is.na(val)) { # if the app creator didnt specifify a value for alpha or fill. Since there is no programmatic ggplot2 default for these aesthetics (when using ggplot2::get_geom_default(geom_point))
            if(aes_name  == "alpha") val <- 1
            else if(aes_name == "fill") val <- "black"
         }
         res[[aes_name]]$value <- val
      }
   }
   return(res)
}



#' Function for inspecting a geom_text layer to determine which cosmetic settings should be available for that layer.
#'
#' @param geom_layer [Layer] ggüöpt2 layer object
#' @param plot_obj [ggplot] A ggplot2 plot object to consider plot-level mappings.
#'
#' @returns a named list where the list names correspond to different aesthetics.
#' each list element itself is a named list with the values "possible" to determine if a cosmetic UI Element should be generated for that element;
#' value which corresponds to the contanst value speficified by the app creator. If a value wasnt specified, it corresponds to the ggplot2 default;
#' layerfield to indicate if this list element correspond to an aesthetic (for geom_point layer every list element corresponds to aesthetic parameters but for boxplots geom params are additionaly analyzed)
inspect_geom_text_layer <- function(geom_layer, plot_obj) {
   res <- list(alpha = list(possible = FALSE, value = NULL, layerfield = "aes_params"),
               size = list(possible = FALSE, value = NULL, layerfield = "aes_params"),
               colour = list(possible = FALSE, value = NULL, layerfield = "aes_params"),
               vjust = list(possible = FALSE, value = NULL, layerfield = "aes_params"),
               hjust = list(possible = FALSE, value = NULL, layerfield = "aes_params"))

   layer_mapping <- geom_layer$mapping
   plot_mapping <- plot_obj$mapping

   mapped_aesthetics <- c()
   if(!(is.null(layer_mapping) || length(layer_mapping) < 1)) {
      mapped_aesthetics <- c(mapped_aesthetics, names(layer_mapping))
   }
   if(!(is.null(plot_mapping) || length(plot_mapping) < 1)) {
      mapped_aesthetics <- c(mapped_aesthetics, names(plot_mapping))
   }
   mapped_aesthetics <- unique(mapped_aesthetics)
   for(aes_name in names(res)) {
      if(!aes_name %in% mapped_aesthetics) {
         res[[aes_name]]$possible <- TRUE
         val <- ggplot2::get_geom_defaults(geom_layer)[[aes_name]]
         if (is.null(val) || is.na(val)) {
            if(aes_name  == "alpha") val <- 1
         }
         res[[aes_name]]$value <- val
      }
   }
   return(res)
}



#' Function for inspecting a geom_bar layer to determine which cosmetic settings should be available for that layer.
#'
#' @param geom_layer [Layer] ggüöpt2 layer object
#' @param plot_obj [ggplot] A ggplot2 plot object to consider plot-level mappings.
#'
#' @returns a named list where the list names correspond to different aesthetics.
#' each list element itself is a named list with the values "possible" to determine if a cosmetic UI Element should be generated for that element;
#' value which corresponds to the contanst value speficified by the app creator. If a value wasnt specified, it corresponds to the ggplot2 default;
#' layerfield to indicate if this list element correspond to an aesthetic (for geom_point layer every list element corresponds to aesthetic parameters but for boxplots geom params are additionaly analyzed)
inspect_geom_bar_layer <- function(geom_layer, plot_obj) {
   res <- list(alpha = list(possible = FALSE, value = NULL, layerfield = "aes_params"),
               fill = list(possible = FALSE, value = NULL, layerfield = "aes_params"),
               colour = list(possible = FALSE, value = NULL, layerfield = "aes_params"))

   layer_mapping <- geom_layer$mapping
   plot_mapping <- plot_obj$mapping

   mapped_aesthetics <- c()
   if(!(is.null(layer_mapping) || length(layer_mapping) < 1)) {
      mapped_aesthetics <- c(mapped_aesthetics, names(layer_mapping))
   }
   if(!(is.null(plot_mapping) || length(plot_mapping) < 1)) {
      mapped_aesthetics <- c(mapped_aesthetics, names(plot_mapping))
   }
   mapped_aesthetics <- unique(mapped_aesthetics)

   for(aes_name in names(res)) {
      if(!aes_name %in% mapped_aesthetics) {
         res[[aes_name]]$possible <- TRUE
         val <- ggplot2::get_geom_defaults(geom_layer)[[aes_name]]
         if (is.null(val) || is.na(val)) {
            if(aes_name  == "alpha") val <- 1
            if(aes_name == "colour") val <- "None" # will be converted into NA again in ggplot_layers reactive
         }
         res[[aes_name]]$value <- val
      }
   }

   return(res)
}





#' Function for inspecting a geom_boxplot layer to determine which cosmetic settings should be available for that layer.
#'
#' @param geom_layer [Layer] ggüöpt2 layer object
#' @param plot_obj [ggplot] A ggplot2 plot object to consider plot-level mappings.
#'
#' @returns a named list where the list names correspond to different aesthetics.
#' each list element itself is a named list with the values "possible" to determine if a cosmetic UI Element should be generated for that element;
#' value which corresponds to the contanst value speficified by the app creator. If a value wasnt specified, it corresponds to the ggplot2 default;
#' layerfield to indicate if this list element correspond to an aesthetic (for geom_point layer every list element corresponds to aesthetic parameters but for boxplots geom params are additionaly analyzed)
inspect_geom_boxplot_layer <- function(geom_layer, plot_obj) {
   # need to differentiate betweed aesthetic params and geom params here
   res_aes <- list(alpha = list(possible = FALSE, value = NULL, layerfield = "aes_params"),
               fill = list(possible = FALSE, value = NULL, layerfield = "aes_params"),
               linetype = list(possible = FALSE, value = NULL, layerfield = "aes_params"),
               linewidth = list(possible = FALSE, value = NULL, layerfield = "aes_params"))

   res_geom_params <- list(staplewidth = list(possible = FALSE, value = NULL, layerfield = "geom_params"),
                           outlier.size = list(possible = FALSE, value = NULL, layerfield = "geom_params"),
                           outlier.colour = list(possible = FALSE, value = NULL, layerfield = "geom_params"),
                           outlier.alpha = list(possible = FALSE, value = NULL, layerfield = "geom_params"))

   layer_mapping <- geom_layer$mapping
   plot_mapping <- plot_obj$mapping

   mapped_aesthetics <- c()
   if(!(is.null(layer_mapping) || length(layer_mapping) < 1)) {
      mapped_aesthetics <- c(mapped_aesthetics, names(layer_mapping))
   }
   if(!(is.null(plot_mapping) || length(plot_mapping) < 1)) {
      mapped_aesthetics <- c(mapped_aesthetics, names(plot_mapping))
   }
   mapped_aesthetics <- unique(mapped_aesthetics)

   for(aes_name in names(res_aes)) {
      if(!aes_name %in% mapped_aesthetics) {
         res_aes[[aes_name]]$possible <- TRUE
         val <- ggplot2::get_geom_defaults(geom_layer)[[aes_name]]
         if (is.null(val) || is.na(val)) {
            if(aes_name  == "outlier.alpha" || aes_name == "alpha") val <- 1
         }
         res_aes[[aes_name]]$value <- val
      }
   }

   mapped_aes_geom_params <- c()
   for(geom_param_name in names(res_geom_params)) {
      if (geom_param_name %in% c("outlier.colour")) {
         if ("colour" %in% mapped_aesthetics) next # not generating a UI element for specifiying outlier colors, if the color of the boxes is specified
      }
      res_geom_params[[geom_param_name]]$possible <- TRUE
      val <- geom_layer$geom_params[[geom_param_name]]
      if (is.null(val) || is.na(val)) {
         if(geom_param_name  == "outlier.alpha") val <- 1
         else if (geom_param_name  == "outlier.colour") val <- "grey50"
      }
      res_geom_params[[geom_param_name]]$value <- val
   }

   res <- c(res_aes, res_geom_params)
   return(res)
}





#' Function for inspecting a geom_line layer to determine which cosmetic settings should be available for that layer.
#'
#' @param geom_layer [Layer] ggüöpt2 layer object
#' @param plot_obj [ggplot] A ggplot2 plot object to consider plot-level mappings.
#'
#' @returns a named list where the list names correspond to different aesthetics.
#' each list element itself is a named list with the values "possible" to determine if a cosmetic UI Element should be generated for that element;
#' value which corresponds to the contanst value speficified by the app creator. If a value wasnt specified, it corresponds to the ggplot2 default;
#' layerfield to indicate if this list element correspond to an aesthetic (for geom_point layer every list element corresponds to aesthetic parameters but for boxplots geom params are additionaly analyzed)
inspect_geom_line_layer <- function(geom_layer, plot_obj) {
   res_aes <- list(alpha = list(possible = FALSE, value = NULL, layerfield = "aes_params"),
                   linetype = list(possible = FALSE, value = NULL, layerfield = "aes_params"),
                   linewidth = list(possible = FALSE, value = NULL, layerfield = "aes_params"),
                   colour = list(possible = FALSE, value = NULL, layerfield = "aes_params"))

   # could be extended here if adding geom_points to a geom_line layer to enable point based hovering
   #res_layer <- list(add_points = list(possible = TRUE, value = FALSE, layerfield = "own_layer"))

   layer_mapping <- geom_layer$mapping
   plot_mapping <- plot_obj$mapping

   mapped_aesthetics <- c()
   if(!(is.null(layer_mapping) || length(layer_mapping) < 1)) {
      mapped_aesthetics <- c(mapped_aesthetics, names(layer_mapping))
   }
   if(!(is.null(plot_mapping) || length(plot_mapping) < 1)) {
      mapped_aesthetics <- c(mapped_aesthetics, names(plot_mapping))
   }
   mapped_aesthetics <- unique(mapped_aesthetics)
   for(aes_name in names(res_aes)) {
      if(!aes_name %in% mapped_aesthetics) {
         res_aes[[aes_name]]$possible <- TRUE
         val <- ggplot2::get_geom_defaults(geom_layer)[[aes_name]]
         if (is.null(val) || is.na(val)) {
            if(aes_name  == "alpha") val <- 1
         }
         res_aes[[aes_name]]$value <- val
      }
   }

   return(res_aes)
}



#' Function for inspecting a geom_step layer to determine which cosmetic settings should be available for that layer.
#'
#' @param geom_layer [Layer] ggüöpt2 layer object
#' @param plot_obj [ggplot] A ggplot2 plot object to consider plot-level mappings.
#'
#' @returns a named list where the list names correspond to different aesthetics.
#' each list element itself is a named list with the values "possible" to determine if a cosmetic UI Element should be generated for that element;
#' value which corresponds to the contanst value speficified by the app creator. If a value wasnt specified, it corresponds to the ggplot2 default;
#' layerfield to indicate if this list element correspond to an aesthetic (for geom_point layer every list element corresponds to aesthetic parameters but for boxplots geom params are additionaly analyzed)
inspect_geom_step_layer <- function(geom_layer, plot_obj) {
   res_aes <- list(alpha = list(possible = FALSE, value = NULL, layerfield = "aes_params"),
                   linetype = list(possible = FALSE, value = NULL, layerfield = "aes_params"),
                   linewidth = list(possible = FALSE, value = NULL, layerfield = "aes_params"),
                   colour = list(possible = FALSE, value = NULL, layerfield = "aes_params"))

   layer_mapping <- geom_layer$mapping
   plot_mapping <- plot_obj$mapping

   mapped_aesthetics <- c()
   if(!(is.null(layer_mapping) || length(layer_mapping) < 1)) {
      mapped_aesthetics <- c(mapped_aesthetics, names(layer_mapping))
   }
   if(!(is.null(plot_mapping) || length(plot_mapping) < 1)) {
      mapped_aesthetics <- c(mapped_aesthetics, names(plot_mapping))
   }
   mapped_aesthetics <- unique(mapped_aesthetics)
   for(aes_name in names(res_aes)) {
      if(!aes_name %in% mapped_aesthetics) {
         res_aes[[aes_name]]$possible <- TRUE
         val <- ggplot2::get_geom_defaults(geom_layer)[[aes_name]]
         if (is.null(val) || is.na(val)) {
            if(aes_name  == "alpha") val <- 1
         }
         res_aes[[aes_name]]$value <- val
      }
   }
   return(res_aes)
}


#' Function for inspecting a geom_col layer to determine which cosmetic settings should be available for that layer.
#'
#' @param geom_layer [Layer] ggüöpt2 layer object
#' @param plot_obj [ggplot] A ggplot2 plot object to consider plot-level mappings.
#'
#' @returns a named list where the list names correspond to different aesthetics.
#' each list element itself is a named list with the values "possible" to determine if a cosmetic UI Element should be generated for that element;
#' value which corresponds to the contanst value speficified by the app creator. If a value wasnt specified, it corresponds to the ggplot2 default;
#' layerfield to indicate if this list element correspond to an aesthetic (for geom_point layer every list element corresponds to aesthetic parameters but for boxplots geom params are additionaly analyzed)
inspect_geom_col_layer <- function(geom_layer, plot_obj) {
   res_aes <- list(alpha = list(possible = FALSE, value = NULL, layerfield = "aes_params"),
                   fill = list(possible = FALSE, value = NULL, layerfield = "aes_params"),
                   linetype = list(possible = FALSE, value = NULL, layerfield = "aes_params"),
                   linewidth = list(possible = FALSE, value = NULL, layerfield = "aes_params"), # macht auch nur Sinn wenn color benutzt wird (und AUCH nicht fill)
                   colour = list(possible = FALSE, value = NULL, layerfield = "aes_params"))


   layer_mapping <- geom_layer$mapping
   plot_mapping <- plot_obj$mapping

   mapped_aesthetics <- c()
   if(!(is.null(layer_mapping) || length(layer_mapping) < 1)) {
      mapped_aesthetics <- c(mapped_aesthetics, names(layer_mapping))
   }
   if(!(is.null(plot_mapping) || length(plot_mapping) < 1)) {
      mapped_aesthetics <- c(mapped_aesthetics, names(plot_mapping))
   }
   mapped_aesthetics <- unique(mapped_aesthetics)

   colour_na <- FALSE
   for(aes_name in names(res_aes)) {
      if(!aes_name %in% mapped_aesthetics) {
         res_aes[[aes_name]]$possible <- TRUE
         val <- ggplot2::get_geom_defaults(geom_layer)[[aes_name]]
         if (is.null(val) || is.na(val)) {
            if(aes_name  == "alpha") val <- 1
            else if(aes_name == "colour") {
               val <- "grey50"
               colour_na <- TRUE
               res_aes[[aes_name]]$possible <- FALSE
            }
         }
         res_aes[[aes_name]]$value <- val
      }
   }


   # If no outline colour is available or configurable, disable linetype and linewidth as well, since they would have no visible effect.
   # This also preserves borderless pie charts
   if (!res_aes[["colour"]]$possible || colour_na) {
      res_aes[["linetype"]]$possible <- FALSE
      res_aes[["linewidth"]]$possible <- FALSE
   }

   return(res_aes)
}





#' Function to remove the value field from capability list. Used to only compare if the actual capabilities have changed and not the values.
#' Because if also the values were considered, this would cause every reexecution of the plot function to reset cosmetic UI values
#'
#' @param x [list] Plot (or Layer) Capability List
#'
#' @returns A List with all value fields removed.
remove_value_field <- function(x) {
   if (is.list(x)) {
      x$value <- NULL
      x[] <- lapply(x, remove_value_field)
   }
   x
}



#' Function to find layers that have not changed regarding their capabilities.
#'
#' @param before [list] Previous capability list.
#' @param after [list] Current capability list.
#'
#' @returns A list of unchanged layers, grouped by geom.
find_unchanged_layers <- function(before, after) {
   res <- list()
   common_geoms <- intersect(names(before), names(after))
   for (geom in common_geoms) {
      before_layers <- before[[geom]]
      after_layers  <- after[[geom]]

      for (i in seq_along(after_layers)) {
         after_layer <- after_layers[[i]]
         match_idx <- vapply(before_layers, function(bl) identical(bl$layer_position, after_layer$layer_position), logical(1))

         if (!any(match_idx)) next

         before_layer <- before_layers[[which(match_idx)[1]]]

         before_clean <- remove_value_field(before_layer)
         after_clean  <- remove_value_field(after_layer)

         if (identical(before_clean, after_clean)) {
            res[[geom]] <- c(res[[geom]], list(before_layer))
         }
      }
   }
   return(res)
}




#' Function to replace layers by their "layer_position". Used to apply values from the cosmetic UI.
#'
#' @param capabilities [list] Existing capabilites grouped by geom types.
#' @param replacement_layers [list] Replacement layers grouped by geom types.
#'
#' @returns A updated capability list containing the new available capabilites.
replace_layers_by_position <- function(capabilities, replacement_layers) {
   for (geom in intersect(names(capabilities), names(replacement_layers))) {
      cap_layers <- capabilities[[geom]]
      rep_layers <- replacement_layers[[geom]]

      for (i in seq_along(rep_layers)) {
         rep_layer <- rep_layers[[i]]

         match_idx <- vapply(cap_layers, function(cl) identical(cl$layer_position, rep_layer$layer_position), logical(1))

         if (any(match_idx)) cap_layers[[which(match_idx)[1]]] <- rep_layer
      }

      capabilities[[geom]] <- cap_layers
   }

   return(capabilities)
}



#' Function to inspect if a ggplot2 plot contains at least one geom_boxplot layer with show_outliers = FALSE.
#' This is problematic because the outliers are not visible anymore but still contained in the layer data used for the drill-down datatable.
#' An informative notification will pop up if this is the case.
#' @param ggplot_obj [ggplot] A ggplot2 plot object.
#'
#' @returns TRUE if at least one GeomBoxplot has outliers = FALSE.
has_boxplot_without_outliers <- function(ggplot_obj) {
   any(vapply(
      ggplot_obj$layers,
      function(layer) {
         if (!inherits(layer$geom, "GeomBoxplot")) {
            return(FALSE)
         }

         isFALSE(layer$geom_params$outliers)
      },
      logical(1)
   ))
}



# Function to calculate  readavle tick intervals for the continous plot axes
# Used for the UI elements to specifiy tick intervals
nice_step <- function(x) {
   if (!is.finite(x) || x <= 0) return(NA_real_)
   p <- 10^floor(log10(x))
   r <- x / p
   if (r <= 1) 1*p
   else if (r <= 2) 2*p
   else if (r <= 5) 5*p
   else 10*p
}
