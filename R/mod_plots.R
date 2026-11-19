#' Create mod_plots ui.
#'
#' @param module_id A non-empty character string identifying the module. The identifier must be unique within the application.
#' @param app_creator_elements vector representing the names of the formals of the plot function.
#'
#' @returns A shiny UI.
#' @export
plots_ui <- function(module_id, app_creator_elements) {
   checkmate::assert_string(module_id, min.chars = 1)
   ns <- shiny::NS(module_id)

   shiny::tagList(
      shinyjs::useShinyjs(),
      shiny::fluidRow(
         tags$script(HTML(sprintf("
           $(document).on('show.bs.dropdown', '#%s .dropdown', function () {
             var $scope = $('#%s');
             $scope.find('.dropdown').not(this)
               .removeClass('show')
               .find('.dropdown-menu').removeClass('show');

             $scope.find('.dropdown').not(this)
               .find('.dropdown-toggle')
               .attr('aria-expanded', 'false');
           });
         ", ns("dropdown_scope"), ns("dropdown_scope")))),
         tags$head(
            tags$style(HTML("
               .cosmetic-dropdown .dropdown-menu {
               max-height: 500px;
               overflow-y: auto;
            }
         "))
         ),
         shiny::div(
            id = ns("dropdown_scope"),
            style = "display: flex; gap: 0.5rem; align-items: center;",
            shiny::tags$div(
               class = "cosmetic-dropdown",
               shiny::tags$span(title = "Calculation Settings",
                                shinyWidgets::dropdownButton(
                                   circle = FALSE, icon = shiny::icon("cog"), right = TRUE,
                                   add_app_creator_ui(app_creator_elements = app_creator_elements, module_id = module_id) # adding UI placeholders for elements derived from plot function parameters to the UI
                                )
               )
            ),
            shiny::tags$div(
               class = "cosmetic-dropdown",
               id = ns("cosmetic_settings_dropdown"),
               shiny::tags$span(title = "Cosmetic Settings",
                                shinyWidgets::dropdownButton(
                                   circle = FALSE, icon = shiny::icon("paintbrush"),
                                   shiny::tags$h3("Cosmetic Settings"),
                                   shiny::tags$br(),

                                   shiny::sliderInput(inputId = ns("plot_height"), "Change height of plot: ", min = 0.1, max = 2, value = 0.5, step = 0.025, ticks = FALSE, pre = "height/width ratio: "),
                                   ui_element_in_div(ui_element = shiny::numericInput(inputId = ns("text_size"), label = NULL, min = 1, max = 20, value = 6, step = 0.5, width = "65px"),
                                                     label = "Set text size: ",
                                                     margin_left = "0px"),
                                   shiny::tags$hr(),
                                   shiny::tags$h5("Legend Settings"),
                                   checkbox_in_div(ui_element = shiny::checkboxInput(inputId  = ns("legend_status"), label = "Show legend", value = TRUE), margin_left = "10px"),
                                   shiny::conditionalPanel(
                                      condition = sprintf("input['%s']", ns("legend_status")),
                                      select_in_div(ui_element =  shiny::selectInput(inputId = ns("legend_position"), label = NULL, choices = c("left", "right"), selected = "right", width = "90px", selectize = TRUE), label = "Legend position: ", margin_left = "12px;", element_height = "8px")
                                   ),
                                   shiny::tags$hr(),
                                   shiny::tags$h5("Axis Settings"),
                                   checkbox_in_div(ui_element = shiny::checkboxInput(inputId = ns("flip_axis"), label = "Flip the plot axes", value = FALSE), margin_left = "10px"),
                                   checkbox_in_div(ui_element = shiny::checkboxInput(inputId = ns("add_labs_descriptions"), label = "Add descriptive labels to the axes", value = TRUE), margin_left = "10px"),
                                   slider_in_div(ui_element = shiny::sliderInput(inputId = ns("rotation_angle"), label = "Rotate x-axis labels: ", ticks = FALSE, post = "°", min = 0, max = 90, value = 0), margin_left = "10px;"),
                                   slider_in_div(shiny::sliderInput(inputId = ns("y_tick_interval"), "Set tick interval for y-axis: ", value = 0, min = 0, max = 1, ticks = FALSE), margin_left = "10px;"), # setting value dynamically in server
                                   slider_in_div(shiny::sliderInput(inputId = ns("x_tick_interval"), "Set tick interval for x-axis: ", value = 0, min = 0, max = 1, ticks = FALSE), margin_left = "10px;"), # setting value dynamically in server
                                   ui_element_in_div(ui_element = numericInput(inputId = ns("grid_linewidth"), label = NULL, min = 0, max = 1, value = 0.5, step = 0.1, width = "65px"), label = "Set grid linewidth:", margin_left = "10px;"),
                                   shiny::uiOutput(ns("conditional_faceting_ui")),
                                   shiny::tags$br(),
                                   shiny::tags$br(),
                                   shiny::tags$hr(),
                                   shiny::div(style = "height: 6px; background-color: #08312A; margin: 1rem 0; width: 100%;"),
                                   shiny::uiOutput(ns("conditional_cosmetic_ui")) # placeholder for Cosmetic UI section
                                )
               )
            ),
            shiny::tags$div(
               id = ns("interactivity_settings_dropdown"),
               class = "cosmetic-dropdown",
               shiny::tags$span(title = "Interactivity Settings",
                                shinyWidgets::dropdownButton(
                                   circle = FALSE, icon = shiny::icon("arrow-pointer"),
                                   shiny::tags$h3(
                                      "Interactivity Settings",
                                      shiny::tags$span(
                                         id = ns("iise"),
                                         shiny::icon("circle-info",
                                                     title = "Please select an element to make the options below available",
                                                     style = "font-size: 16px; color: grey; margin-left: 4px"
                                         )
                                      )
                                   ),
                                   shiny::checkboxInput(inputId = ns("enable_drilldown_tt"),
                                                        label = shiny::tagList(
                                                           "Enable Hovering and Drilldown Interactivity",
                                                           shiny::icon(
                                                              "circle-info",
                                                              id = ns("info_icon_interactivity_settings"),
                                                              title = paste0("Enabling drilldown and hover details provides more interactive insights, but it can slow down loading and updates. \n\n",
                                                                             "If you are currently adjusting the plot or changing settings, you can disable these features to make updates faster and smoother.\n",
                                                                             "You can turn them back on at any time when you need to explore the data in more detail."),
                                                              style = "color: grey; margin-left: 4px"
                                                           )
                                                        ),
                                                        value = TRUE),
                                   div(
                                      id = ns("interactivity_options_div"),
                                      slider_in_div(shiny::selectizeInput(inputId = ns("ggiraph_selection_level"),
                                                                          label = shiny::tagList(
                                                                             "Include in selection level",
                                                                             shiny::icon(
                                                                                "circle-info",
                                                                                title = paste0("Controls which elements are selected when clicking an element in the plot. ",
                                                                                               "The chosen variables determine what must match: \n",
                                                                                               "  - If all variables are chosen, only the clicked element is selected. \n",
                                                                                               "  - If only some variables are chosen, all elements with matching values in the chosen variables are selected. \n",
                                                                                               "  - If no variables are chosen, all elements are selected."),
                                                                                style = "color: grey; margin-left: 4px"
                                                                             )
                                                                          ),
                                                                          choices = c(""),
                                                                          selected = c(""),
                                                                          multiple = TRUE,
                                                                          options = list(placeholder = "Selecting all elements")), margin_left = "10px;", margin_top = "10px;"),
                                      slider_in_div(shiny::sliderInput(inputId = ns("user_opacity"), label = "Opacity of not selected Elements: ", min = 0, max = 100, value = 50, ticks = FALSE, post = "%"), margin_left = "10px;"),
                                      slider_in_div(shiny::sliderInput(inputId = ns("user_saturation"), label = "Saturation of not selected Elements: ", min = 0, max = 100, value = 50, ticks = FALSE, post = "%"), margin_left = "10px;")
                                   )

                                )
               )
            )
         )
      ),
      shiny::div(ggiraph::girafeOutput(outputId = ns("girafe_plot"), width = "100%", height = NULL)), # Output when a ggplot2 plot is returned by the plot function
      shiny::div(plotly::plotlyOutput(outputId = ns("plotly_plot"), width = "100%", height = "70vh")), # Output when a plotly plot is returned by the plot function
      shiny::tags$hr(id = "division_line"),
      shiny::uiOutput(outputId = ns("datatable_title")),
      DT::dataTableOutput(outputId = ns("drilldown_viewer"), height = 1100)
   )
}








#' Function for creating the dv.customplots server.
#'
#' @param dataset_list `[reactive(list(data.frame))]` A reactive List of named datasets
#' @param on_sbj_click `[function | NULL]` Function to allowing jumpting to the dv.papo module
#'
#' @inheritParams mod_plots
#' @returns The clicked subject_id if applicable.
#' @export
plots_server <- function(module_id,
                         subjid_var,
                         dataset_list,
                         dataset_names,
                         plot_function,
                         ui_args,
                         on_sbj_click = NULL) {


   systemfonts::register_font(name = "Arial", plain = systemfonts::font_info("Arial")$path[1])

   shiny::moduleServer(module_id, function(input, output, session) {
      # reactiveVal for storing app creator ui information:
      ui_infos <- shiny::reactiveValues(
         app_creator_ui = NULL,
         ui_dependencies = NULL,
         ui_elements = NULL,
         all_reactive_ids = NULL
      )



      v_dataset_list <- shiny::reactive({
         #print("v_dataset_list running r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r")

         dataset_list <- dataset_list()
         validate_df_rows(dataset_list = dataset_list) # checking (nrow(df) != 0) for all datasets

         # Checking, if UI Elements with dynamically derived choices still have at least one choice
         initial_loading <- is.null(ui_infos$app_creator_ui)
         if (!initial_loading) { # because when loading initially, the app creator UI Elements are not represented in the Server yet
            rule_ui_ids <- setdiff(ui_infos$all_rule_elements_ids, dataset_names)
            rule_based_elements <- ui_infos$app_creator_ui[names(ui_infos$app_creator_ui) %in% rule_ui_ids]
            empty_choices <- collect_empty_choice_elements(rule_based_elements = rule_based_elements, dataset_list = dataset_list)

            are_choices_empty <- length(empty_choices) > 0
            if (are_choices_empty) {
               msg <- build_empty_choice_messages(empty_choices)
               freeze_with_reason(id = "dropdown_scope", reason = msg)
               shiny::validate(shiny::need(!are_choices_empty, msg))
            }
         }
         unfreeze(id = "dropdown_scope")
         return(dataset_list)
      }, label = "v_dataset_list") |> shiny::bindEvent(dataset_list())




      # Observer for creating the App Creator UI Section
      initial_loading_rv <- shiny::reactiveValues()
      shiny::observe({
         #print("OBS UI RENDERING -o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o")
         datasets <- v_dataset_list()
         restoring <- r_values$update_list$restoring


         if (!restoring) { # not necessary when opening a bookmark
            # Creating metadata describing the App Creator UI
            app_creator_ui <- get_app_creator_ui(plot_function = plot_function, ui_args = ui_args, datasets = datasets)
            ui_dependencies <- get_ui_dependencies(app_creator_ui = app_creator_ui)
            all_rule_elements_ids <- unique(c(names(ui_dependencies$dependency_by_source), unlist(ui_dependencies$dependency_by_source))) # all ids of App Creator UI Elements involved in rules and datasets involved in rules
            no_rule_ui_ids <- setdiff(names(app_creator_ui), all_rule_elements_ids) # all IDs of App Creator UI Elements that are not involved in rules

            ui_infos$app_creator_ui <- app_creator_ui
            ui_infos$ui_dependencies <- ui_dependencies
            ui_infos$all_rule_elements_ids <- all_rule_elements_ids
            lapply(all_rule_elements_ids, function(id) initial_loading_rv[[id]] <- TRUE)

            ui_infos$no_rule_ui_ids <- no_rule_ui_ids

            # Checking if the supplied default configuration of the plot produces a valid plot object
            args_for_plot <- prepare_args(fun = plot_function,
                                          args_datasets = datasets,
                                          static_input = ui_infos$app_creator_ui) # using static input because UI Elements for the App Creator UI are not created yet
            plt <- do.call(what = plot_function, args = args_for_plot)
            checkmate::assert_true(ggplot2::is_ggplot(plt) || setequal(c("plotly", "htmlwidget"), class(plt))) # only currently supported classes of returned plot object are ggplot2 and plotly
         }
         restoring_values <- NULL
         if (restoring) { # to create non rule based UI Elements here using the Bookmarked value instead of the default value. The value for the rule based Elements is set in their evaluate_rules_for function anyways.
            lst <- shiny::reactiveValuesToList(r_values)
            lst <- lst$update_list$updates
            new_element_names <- ui_infos$no_rule_ui_ids
            restoring_values <- lst[names(lst) %in% new_element_names]
         }

         ui_elements <- create_ui_elements(app_creator_ui = ui_infos$app_creator_ui, ns = shiny::NS(module_id), restoring_values = restoring_values) # create them here, because when bookmarking non reactive Elements the restoring value should be used.
         ui_infos$ui_elements <- ui_elements

         # Rendering UI Elements:
         lapply(ui_infos$ui_elements, function(elem) {
            id <- paste0("div_", elem$id) # because each App Creator UI Element is in a div
            output[[id]] <- shiny::renderUI({
              elem$element
              })
            shiny::outputOptions(output, id, suspendWhenHidden = FALSE) # to create the plot directly when the module is loaded, because else the dropdown button would have to be opened manually first
         })
         # shinyjs::hide("girafe_plot")
         # shinyjs::hide("plotly_plot")
         # shinyjs::hide("drilldown_viewer")
         # shinyjs::hide("datatable_title")

      }, label = "UI Rendering") |> shiny::bindEvent(v_dataset_list(), once = TRUE, label = "UI Rendering")





      # ------------ BOOKMARKING -------------
      # Store the selected group and sel. levels as reactive values in order to restore them correctly after bookmarking
      r_values <- shiny::reactiveValues(
         # using ...$restoring flags to only update the UI with the bookmarked values once

         update_list = list(updates = NULL, restoring = FALSE),
         initial_ui_infos = list(app_creator_ui = NULL,
                                 ui_elements = NULL,
                                 ui_dependencies = NULL,
                                 all_rule_elements_ids = NULL),
         scale_x = list(restoring = FALSE, val = NULL),
         scale_y = list(restoring = FALSE, val = NULL),
         selected_element = list(value = NULL, restoring = FALSE),
         ggiraph_selection_level_update = list(value = NULL, restoring = FALSE)
      )

      # To make bookmarking work also for r_values
      shiny::onBookmark(function(state) {
         state$values$initial_ui_infos <- reactiveValuesToList(ui_infos)
         state$values$cosmetic_ui <- capabs_of_current_plot() # so that when bookmarking, the reactive ggplot_layers knows for which values to wait.
         state$values$old_ggiraph_selection_lvl <- old_ggiraph_selection_level()
         state$values$old_facet_labelling <- old_facet_labelling()
         state$values$last_selected_layer_pos <- last_selected_layer_pos()
      })

      shiny::onRestore(function(state) {
         if (length(state$input) > 0) { # makes sure that the default_vars are displayed at app launch with SSO
            ui_ids <- names(state$input)
            params <- names(formals(plot_function))
            update_ids <- intersect(ui_ids, params) # gettings the IDs of the app creator ui elements that need update_id_element() to be called
            update_input <- state$input[names(state$input) %in% update_ids]

            # updating the UI elements to their bookmarked value
            r_values$update_list$updates <- update_input
            for (info_element in names(state$values$initial_ui_infos)) {
               ui_infos[[info_element]] <- state$values$initial_ui_infos[[info_element]]
            }

            # setting the cosmetic ui capabilities and its values when the bookmark was created back to the reactive value.
            capabs_of_current_plot(state$values$cosmetic_ui)
            old_facet_labelling(state$values$old_facet_labelling)
            last_selected_layer_pos(state$values$last_selected_layer_pos)

            r_values$update_list$restoring <- TRUE
            r_values$scale_x$restoring <- TRUE
            r_values$scale_x$val <- state$input[["x_tick_interval"]]
            r_values$scale_y$restoring <- TRUE
            r_values$scale_y$val <- state$input[["y_tick_interval"]]
            r_values$selected_element$restoring <- TRUE
            r_values$selected_element$value <- state$input$girafe_plot_selected
            r_values$ggiraph_selection_level_update$value <- c("", state$input[["ggiraph_selection_level"]])
            r_values$ggiraph_selection_level_update$restoring <- TRUE
         }
      })





      # Rules checking for the inital state using the set default values by the app creator
      inputs_ready <- reactive({
         #print("inputs_ready r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r")
         all_ui_ids <- names(ui_infos$app_creator_ui)
         ui_rendered <- all(all_ui_ids %in% names(input)) # waiting for all app creator UI Elements to be created
         ready <- !is.null(v_dataset_list()) && ui_rendered
         req(ready)  # the following inital state observer only executes once. This must happen after all App Creator UI inputs are already created.
         ready
      }, label = "inputs_ready reactive") |> shiny::bindEvent(list(v_dataset_list(), names(input)), label = "inputs_ready reactive")




      ui_reactives <- shiny::reactiveValues()
      invalidation_list <- shiny::reactiveValues()
      # observer for creating reactives and observers for the App Creator UI Elements.
      shiny::observe({
         #print("OBS Initial State -o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o")
         req(inputs_ready())

         # Creating reactives for all datasets.
         lapply(dataset_names, function(id) {
            ui_reactives[[id]] <- shiny::reactive({
               #print(paste0("dataset reactive of ", id, " running -r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r"))
               req(v_dataset_list()[[id]])
               return(v_dataset_list()[[id]])
            })
         })


         # Creating reactives and observers for all rule based UI Elements
         rule_ui_ids <- setdiff(ui_infos$all_rule_elements_ids, dataset_names)
         lapply(rule_ui_ids, function(id) {
            sources <- ui_infos$ui_dependencies$dependency_by_target[[id]] # dataset source from which the choices are derived for that App Creator UI Element
            invalidation_list[[id]] <- FALSE

            ui_reactives[[id]] <- shiny::reactive({
               #print(paste0("rule ui_reactive of ", id, " running -r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r"))

               value <- input[[id]]
               element <- ui_infos$app_creator_ui[[id]]
               choices <- get_choices_for(element = element, datasets = v_dataset_list())
               req(all(value %in% choices))

               val_is_null <- is.null(value)
               if (val_is_null) { # safeguard if App User manually deselects all selections in a multiple selection input
                  shiny::validate(shiny::need(!val_is_null, paste0("Please select a value for ", id)))
               }
               invalidation_list[[id]] <- TRUE
               return(value)
            })

            # creating the corresponding observer on the source dataset
            shiny::observe({
               lapply(sources, function(source_id) {
                  req(ui_reactives[[source_id]]())
               })
               #print(paste0("OBS for ", id, " running -o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o"))
               element <- ui_infos$app_creator_ui[[id]]
               default_val <- NULL # default_val will be NULL for "normal" Propagations (not intial module start or bookmarking)
               if (shiny::isolate(r_values$update_list$restoring)) default_val <- shiny::isolate(r_values$update_list$updates[[id]])
               else if (shiny::isolate(initial_loading_rv[[id]])) {
                  default_val <- element$default_value
                  initial_loading_rv[[id]] <- FALSE
               }

               value_changed <- evaluate_rules_for(element = element,
                                                   session = session,
                                                   reactive_inputs = list(server_input = input, datasets = shiny::isolate(v_dataset_list())),
                                                   default_value = default_val,
                                                   apply_updates = TRUE)

               if (value_changed) invalidation_list[[id]] <- FALSE
            })
         })


         # Creating reactives for all not rule based UI Elements
         no_rule_ui_ids <- ui_infos$no_rule_ui_ids
         lapply(no_rule_ui_ids, function(id) {
            element <- ui_infos$app_creator_ui[[id]]
            ui_reactives[[id]] <- shiny::reactive({
               #print(paste0("non rule ui_reactive of ", id, " running -r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r"))
               value <- input[[id]]
               val_is_null <- is.null(value)
               if (val_is_null) { # safeguard if App User manually deselects all selections in a multiple selection input
                  shiny::validate(shiny::need(!val_is_null, paste0("Please select a value for ", id)))
               }
               return(value)
            })
         })

      }, label = "Initial State Observer") |> shiny::bindEvent(inputs_ready(), once = TRUE, label = "Initial State Observer")





      plt_by_app_creator <- shiny::reactive({
         req(length(shiny::reactiveValuesToList(ui_reactives)) > 0) # is important so that the first execution of this reactive stops, because the Initial State OBS hasn't executed yet
         req(v_dataset_list()) # declaring dependency on dataset list to make this reactive react on global filter changes but also to maintain the reactive chain from start (v_dataset_list) to end (renderGirafe) to enable to shiny::validate() in the UI

         #print("plt_by_app_creator running r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r")
         res <- list(plot = NULL, class = NULL)

         # declaring dependencies on the App Creator UI Elements:
         rule_ui_ids <- setdiff(ui_infos$all_rule_elements_ids, dataset_names)
         lapply(rule_ui_ids, function(id) {
            req(ui_reactives[[id]]())
            req(shiny::isolate(invalidation_list[[id]]))
         })

         # preparing the arguments for plot function call
         args <- prepare_args(fun = plot_function,
                              args_datasets = shiny::isolate(v_dataset_list()),
                              reactive_input = ui_reactives)

         # using tryCatch so that erros in the App Creator defined plot function don't lead to a crash of the module
         plot <- tryCatch(expr = {
           do.call(what = plot_function, args = args)
           },
           error = function(e) {
             err <- e$message
             return(paste("Can't produce plot with the current settings because of the following error: \n", err))
             })


         # App Creators may also return characters inside the plot function to give more informative feedback for invalid configurations or data states
         if (is.character(plot)) {
            shiny::validate(shiny::need(!is.character(plot), plot)) # show app creator error messages that were returned by the app creator function.
         }
         res$plot <- plot

         # determining plot class and validating that the data in the plot object has at least one row
         if (ggplot2::is_ggplot(plot)) {
            shiny::validate(shiny::need(nrow(plot$data) > 0, "Settings caused plot to lose all rows."))
            res$class <- "ggplot"
         } else if (setequal(c("plotly", "htmlwidget"), class(plot))) {
            shiny::validate(shiny::need(nrow(plotly::plotly_data(plot)) > 0, "Settings caused plot to lose all rows."))
            res$class <- "plotly"
         } else {
            shiny::validate(shiny::need(any(c("ggplot", "plotly") %in% class(plot)), "Returned object is not a plot of a supported visualization library (ggplot2 or plotly)."))
         }

         return(res)
      }, label = "plt_by_app_creator")



      # conditionally hiding or showing the outputs, cosmetic settings and interactity settings dropdown buttons
      shiny::observe({
         if (plt_by_app_creator()$class == "plotly") {
            shinyjs::hide("cosmetic_settings_dropdown") # hiding since no cosmetic settings are implemented for plotly
            shinyjs::hide("interactivity_settings_dropdown") # -"-
            shinyjs::hide("girafe_plot")
            shinyjs::show("plotly_plot")
         } else {
            shinyjs::show("cosmetic_settings_dropdown")
            shinyjs::show("interactivity_settings_dropdown")
            shinyjs::show("girafe_plot")
            shinyjs::hide("plotly_plot")
         }

      })

      # Observer for displaying informativ messages if a plot has a configuration that may lead to inconsistencies
      shiny::observe({
         plt <- plt_by_app_creator()

         if (plt$class == "ggplot") {
            # if a geom_boxplot layer has outliers = FALSE, the outliers are hidden. But they are still in the layer data used for the drilldown table
            no_outliers <- has_boxplot_without_outliers(ggplot_obj = plt$plot)
            if (no_outliers) {
               #print(paste("No outliers: ", no_outliers))
               shiny::showNotification("Datatable might display additional rows, because Outliers are hidden.", type = "warning", duration = 20)
            }
         }
      })


      # ------------------------------------------------------- Cosmetic Settings logic ---------------------------------------------
      # reactive for analyising the ggplot2 object and deriving "capabilities" for the cosmetic ui and interactivity settings
      plt_capabilities <- shiny::reactive({
         req(plt_by_app_creator()$class == "ggplot")
         req(plt_by_app_creator())
         #print("plt_capabilities running r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r")
         plt <- plt_by_app_creator()$plot
         plot_capabilities <- get_plot_capabilities(ggplot_obj = plt)
         plot_capabilities <- plot_capabilities$layer_capabilities
         return(plot_capabilities)
      })


      # analysing faceting capabilities
      faceting_capabilities <- shiny::reactive({
         req(plt_by_app_creator())
         #print("faceting_capabilities running r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r")
         plt <- plt_by_app_creator()$plot
         plot_capabilities <- get_plot_capabilities(ggplot_obj = plt) # get_plot_capabilities, because it is called also in plt_capabilities.
         faceting <- plot_capabilities$faceting
         return(faceting)
      })

      # getting the used coord in the ggplot2 plot. Important for grid and axis settings. And also to know if the plot is a pie chart.
      coord_capabilities <- shiny::reactive({
         req(plt_by_app_creator())
         #print("coord_capabilities running r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r")
         plt <- plt_by_app_creator()$plot
         coord_theta <- !is.null(plt$coordinates$theta)
         return(coord_theta)
      })


      # Observer triggering a new UI Rendering if Plot Capabilities have changed
      capabilities_compare_rendering <- shiny::reactiveVal()
      faceting_compare_rendering <- shiny::reactiveVal()
      shiny::observe({
         req(plt_capabilities())
         req(faceting_capabilities())
         #print("OBS Trigger Cosmetic Rendering: -o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o")
         plot_capabilities <- plt_capabilities()
         old_capabilities <- shiny::isolate(capabilities_compare_rendering())

         # only render new, if the capabilities have changed (not taking values into account)
         layer_capabilities_changed <- TRUE

         if (is.null(old_capabilities)) {
           layer_capabilities_changed <- TRUE
         } else {
            old_capabs_clean <- remove_value_field(old_capabilities)
            current_capabs_clean <- remove_value_field(plot_capabilities)

            if (identical(old_capabs_clean, current_capabs_clean)) {
              layer_capabilities_changed <- FALSE
            } else {
              layer_capabilities_changed <- TRUE
            }
         }


         faceting_capabilities <- faceting_capabilities()
         old_faceting_capabilities <- shiny::isolate(faceting_compare_rendering())
         faceting_capabilities_changed <- TRUE
         if (is.null(old_faceting_capabilities)) faceting_capabilities_changed <- TRUE
         else if (identical(faceting_capabilities, old_faceting_capabilities)) {
            faceting_capabilities_changed <- FALSE
         }

         if (layer_capabilities_changed) {
            capabilities_compare_rendering(plot_capabilities)
            render_ui_trigger <- render_ui_trigger(render_ui_trigger() + 1L)
         }

         if (faceting_capabilities_changed) {
            faceting_compare_rendering(faceting_capabilities)
            render_faceting_trigger <- render_faceting_trigger(render_faceting_trigger() + 1L)
         }
      })


      render_faceting_trigger <- shiny::reactiveVal(0L)
      output[["conditional_faceting_ui"]] <- shiny::renderUI({
         #print("FACETING CAPABILITIES Cosmetic Rendering: -o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o")
         req(shiny::isolate(faceting_capabilities()))

         faceting_capabilities <- shiny::isolate(faceting_capabilities())
         if (!faceting_capabilities$active) return(NULL)

         cosmetic_faceting_elements <- create_faceting_ui_elements(faceting_capabilities = faceting_capabilities,
                                                                   module_id = module_id,
                                                                   old_dim_value = shiny::isolate(input[["faceting_dimension_n"]]),
                                                                   old_position_value = shiny::isolate(input[["strip_position"]]),
                                                                   old_labeling_choice = shiny::isolate(input[["faceting_labeling"]]))

         dimension_elem <- cosmetic_faceting_elements[["dimension_elem"]]
         position_elem <- cosmetic_faceting_elements[["position_elem"]]
         labeling_elem <- cosmetic_faceting_elements[["labeling_elem"]]

         ui_render_elements <- list()
         ui_render_elements[[1]] <- shiny::tags$hr()
         ui_render_elements[[2]] <- shiny::tags$h5("Faceting settings")
         ui_render_elements[[3]] <- dimension_elem
         ui_render_elements[[4]] <- position_elem
         ui_render_elements[[5]] <- labeling_elem

         ui_render_elements
      }) |> shiny::bindEvent(render_faceting_trigger())
      shiny::outputOptions(output, "conditional_faceting_ui", suspendWhenHidden = FALSE) # to render the UI while the module is initializing




      # used ncol / nrow. Using debounce since this value may change repeatedly in a short time and faceting may be computationally expensive
      faceting_dimension_n <- shiny::debounce(
         shiny::reactive({
            #print("faceting_dimension_n running r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r")
            val <- input[["faceting_dimension_n"]]
            return(val)
         }),
         millis = 400
      )




      facet_title_position <- shiny::reactive({
         #print("facet_title_position running r-r-r-r-r-r-r--rr-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r--r-r-r-r")
         val <- input[["strip_position"]]
         req(!is.null(val))
         return(val)
      })


      old_facet_labelling <- shiny::reactiveVal(NULL)
      facet_title_labelling <- shiny::reactive({
         #print("facet_title_labelling running r-r-r-r-r-r-r--rr-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r--r-r-r-r")
         val <- input[["faceting_labeling"]]

         faceting_capabilities <- faceting_capabilities()
         choices_for_labeling <- faceting_capabilities$choices_for_labeling

         new_rendered_value  <- TRUE
         old_value <- shiny::isolate(old_facet_labelling())
         if (is.null(old_value)) new_rendered_value <- TRUE
         else if (old_value %in% names(choices_for_labeling)) {
            new_rendered_value <- FALSE
         }


         if (new_rendered_value) {
            used_labeling <- faceting_capabilities$used_labeling
            req(val == used_labeling)
         }
         shiny::isolate(old_facet_labelling(val))
         return(val)
      })



      # rendering the Elements in the Cosmetic Dropdown Button
      capabs_of_current_plot <- shiny::reactiveVal(NULL) # this reactive contains the plot capabilities with the values of the last used plot. It is updated in plt_by_module
      render_ui_trigger <- shiny::reactiveVal(0L)
      output[["conditional_cosmetic_ui"]] <- shiny::renderUI({
         #print("PLOT CAPABILITIES Cosmetic Rendering: -o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o")
         req(shiny::isolate(plt_capabilities()))

         plot_capabilities <- shiny::isolate(plt_capabilities())
         old_capabs_with_values <- shiny::isolate(capabs_of_current_plot())

         # use the default values out of the plot function again for layers whose capabilities have changed.
         if (!is.null(old_capabs_with_values)) {
            layers_unchanged_capabs <- find_unchanged_layers(before = old_capabs_with_values, after = plot_capabilities)
            if (length(layers_unchanged_capabs) > 0) {
               plot_capabilities <- replace_layers_by_position(capabilities = plot_capabilities,
                                                               replacement_layers = layers_unchanged_capabs)
            }
         }

         # creating cosmetic UI elements
         cosmetic_ui_elements <- create_cosmetic_ui_elements(plot_capabilities = plot_capabilities,
                                                             module_id = module_id)

         ui_render_elements <- list()
         dividing_line <- shiny::tags$hr()
         for (layer in cosmetic_ui_elements) {
            section_header <- create_section_header(layer = layer, cosmetic_ui_elements = cosmetic_ui_elements)
            section_header_element <- shiny::tags$h5(section_header)
            geom_ui_elements <- layer$geom_ui
            uis_only <- lapply(geom_ui_elements, function(x) x$ui_elem)
            res <- list(section_header_element)
            res <- c(res, uis_only, list(dividing_line))
            ui_render_elements <- c(ui_render_elements, res)
         }
         ui_render_elements
      }) |> shiny::bindEvent(render_ui_trigger())
      shiny::outputOptions(output, "conditional_cosmetic_ui", suspendWhenHidden = FALSE) # to render the UI while the module is initializing




      # reactive for applying the cosmetic settings to the layers in the plot
      layer_values_comparison <- shiny::reactiveValues()
      plot_compare <- shiny::reactiveVal(NULL)
      ggplot_layers <- shiny::reactive({
         #print("ggplot_layers reactive running r-r-r-r--rr-r-r-r-r-r-rr-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r")
         req(plt_capabilities())

         new_plot_capabilities <- plt_capabilities()
         old_plot_capabilities <- shiny::isolate(capabs_of_current_plot())

         # Did the UI render new?
         new_render <- FALSE
         if (is.null(old_plot_capabilities)) {
            new_render <- TRUE
         } else {
            old_capabs_clean <- remove_value_field(old_plot_capabilities)
            current_capabs_clean <- remove_value_field(new_plot_capabilities)

            if (identical(old_capabs_clean, current_capabs_clean)) new_render <- FALSE
            else new_render <- TRUE
         }

         plt_capabilities <- new_plot_capabilities
         if (new_render) {
            if (!is.null(old_plot_capabilities)) {
               layers_unchanged_capabs <- find_unchanged_layers(before = old_plot_capabilities, after = new_plot_capabilities)
               if (length(layers_unchanged_capabs) > 0) {
                  plt_capabilities <- replace_layers_by_position(capabilities = new_plot_capabilities,
                                                                 replacement_layers = layers_unchanged_capabs)
               }
            }
            capabs <- unlist(plt_capabilities, recursive = FALSE)
            # removing layer parameters from the capabailities which dont have corresponding UI Elements (when parameter is mapped to a dataset variable in aes())
            capabs <- lapply(capabs, function(geom) {
               keep_idx <- vapply(geom$elements, function(el) isTRUE(el$possible), logical(1))
               geom$elements <- geom$elements[keep_idx]
               geom
            })

            # if there was a new render Capabs waiting for the UI to update the inputs. already contains the new capabilities (including the value to set)
            lapply(capabs, function(layer) {
               lapply(layer$elements, function(element) {
                  req(element$value == input[[element$id]])
               })
            })
         } else { # no new render
            capabs <- unlist(plt_capabilities, recursive = FALSE)
            # removing layer parameters from the capabailities which dont have corresponding UI Elements (when parameter is mapped to a dataset variable in aes())
            capabs <- lapply(capabs, function(geom) {
               keep_idx <- vapply(geom$elements, function(el) isTRUE(el$possible), logical(1))
               geom$elements <- geom$elements[keep_idx]
               geom
            })
         }

         new_plot <- shiny::isolate(plt_by_app_creator()$plot)
         old_plot <- shiny::isolate(plot_compare())
         plot_changed <- TRUE
         if (is.null(old_plot)) plot_changed <- TRUE
         else if (identical(new_plot, old_plot)) plot_changed <- FALSE
         else plot_changed <- TRUE

         plt <- new_plot



         new_layers <- lapply(capabs, function(layer) {
            ui_elements <- layer$elements
            ids <- unlist(lapply(ui_elements, function(el) el[["id"]]), use.names = FALSE)
            lapply(ids, function(id) req(!is.null(input[[id]])))

            # now filtering out elements with ui_elements$id$layerfield == "own_layer"
            keep <- vapply(ui_elements, function(element) element$layerfield != "own_layer", logical(1))
            ui_elements_filtered <- ui_elements[keep]
            ids_filtered <- unlist(lapply(ui_elements_filtered, function(el) el[["id"]]), use.names = FALSE)

            any_changed <- any( # checking if any UI Input belonging to that layer has changed
               vapply(ids_filtered, function(id) {
                  changed <- FALSE
                  new_val <- input[[id]]
                  if (is.null(shiny::isolate(layer_values_comparison[[id]]))) changed <- TRUE
                  else if (!identical(shiny::isolate(layer_values_comparison[[id]]), new_val)) changed <- TRUE
                  layer_values_comparison[[id]] <- new_val
                  changed
               }, logical(1))
            )

            # if a layer has changed, the UI input value is applied:
            if (any_changed || plot_changed) { # if the plot changed, all layers need to be exchanged with the inputs. To apply the current selected cosmetic settings again.
               current_plot_layer <- plt$layers[[layer$layer_position]]

               for (param in names(ui_elements_filtered)) {
                  id <- ui_elements_filtered[[param]]$id
                  layerfield <- ui_elements_filtered[[param]]$layerfield
                  if (layerfield != "own_layer") {
                     if (!is.na(input[[id]])) { # NA check because App Users may use keyboard to set a value in a numeric input and when everything is removed, the value is NA
                        if (input[[id]] == "None") val <- NA
                        else val <- input[[id]]
                        current_plot_layer[[layerfield]][[param]] <- val
                     }
                  }
               }
               new_layer <- list(layer = current_plot_layer, position = layer$layer_position)
            }
         })
         new_layers <- new_layers[vapply(new_layers, function(elem) !is.null(elem), logical(1))]

         # possible extension: if a automatically module generated UI Element should be able to add a layer to the plot (e.g. adding point layer to a lineplot to enable value based hovering) this could be made here
         # ...
         add_layers <- list() # additional layers (that are not in the plot capabilities themselves) to add to the plot (e.g. a geom_point layer for displaying the points for a geom_line layer in the capabilites). They need to be added at the very end to the layers of the ggplot Object, so that the layer positions for the capabilities layers stay the same


         all_plot_layers <- plt$layers
         # exchaning the old layers with the new layers for the layers that have changed through a cosmetic setting
         for (layer in new_layers) {
            layer_element <- layer$layer
            position <- layer$position
            all_plot_layers[[position]] <- layer_element
         }
         new_plot_layers <- c(all_plot_layers, add_layers)

         return(new_plot_layers)
      })



      # reactive for checkbox to add dataset labels to axis titles if the titles correspond to a dataset column
      add_labs_descriptions <- shiny::reactive({
         #print("add_labls_descriptions running r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r")
         val <- input[["add_labs_descriptions"]]
      })


      # reactive for rotating the x axis labels
      rotation_angle <- shiny::reactive({
         #print("rotation_angle running r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r")
         angle <- input[["rotation_angle"]]
         return(angle)
      }, label = "rotation_angle")


      # reactive for flipping plot axes
      flip_axis <- shiny::reactive({
         #print("flip_axis running r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r")
         res <- input[["flip_axis"]]
         return(res)
      })


      # debounced reactive for setting the text size in the plot
      text_size <- shiny::debounce(
         shiny::reactive({
            #print("text_size running r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r")
            size <- input[["text_size"]]
            if (is.na(size)) size <- 1
            return(size)
         }, label = "rotation_angle"),
         millis = 400
      )


      # reactive for legend
      legend <- shiny::reactive({
         #print("legend running r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r")
         legend_status <- legend_status()
         legend_position <- legend_position()
         lgd <- if (!legend_status) "none" else legend_position
         lgd
      })

      # reactive for legend position
      legend_position <- shiny::reactive({
         #print("legend_position running r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r")
         lp <- input[["legend_position"]]
         lp
      })

      # reactive for showing/hiding the legend
      legend_status <- shiny::reactive({
         #print("legend_status running r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r")
         status <- input[["legend_status"]]
         status
      })


      # reactive for linewidth of grids in the plot
      grid_linewidth <- shiny::debounce(
         shiny::reactive({
            #print("grid linewidth r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r")
            val <- input[["grid_linewidth"]]
            val
         }),
         millis = 400
      )


      # reactive for the ggplot2 theme
      whole_theme <- shiny::reactive({
         #print("whole team running r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r")

         res_list <- list()
         rotation_angle <- rotation_angle()
         text_size <- text_size()
         legend_pos <- legend()
         font <- "Arial"
         grid_alpha <- grid_linewidth()
         if (!is.na(grid_alpha) && grid_alpha > 0) {
            grid_element_line <- ggplot2::element_line(linewidth = grid_alpha)
         } else {
            grid_element_line <- ggplot2::element_blank()
         }

        plt_capabs <- shiny::isolate(plt_capabilities())
        if (any(names(plt_capabs) == "geom_col")) {
            grid_element_line <- ggplot2::element_blank()
         }

        # text size influences axis labels, plot title, faceting titles, legend text
         theme_obj <- ggplot2::theme(
            axis.text = ggplot2::element_text(size = text_size,  family = font),
            title = ggplot2::element_text(size = text_size * 1.5, face = "bold", family = font),
            strip.text = ggplot2::element_text(size = text_size, family = font),
            legend.position = legend_pos,
            legend.text = ggplot2::element_text(size = text_size + 1,  family = font),
            legend.title = ggplot2::element_text(size = (text_size + 1) * 1.5,  family = font),
            legend.key.size = ggplot2::unit(text_size / 20, "cm"),
            panel.grid.major = grid_element_line,
            panel.grid.minor = grid_element_line
         )


         # deactivate grid lines for pie charts. Because else the plot would contain axis labels around the pie chart, even if the App Creator didnt specify that
         is_piechart <- shiny::isolate(coord_capabilities())
         if (is_piechart) {
            theme_obj <- theme_obj +
               ggplot2::theme(
                  axis.text = ggplot2::element_blank(),
                  panel.grid.major = ggplot2::element_blank(),
                  panel.grid.minor = ggplot2::element_blank()
               )
         }

         if (rotation_angle > 0) theme_obj <- theme_obj + ggplot2::theme(axis.text.x = ggplot2::element_text(angle = rotation_angle, vjust = 1, hjust = 1)) # because of weird placement behaviour if it's applied with rotation_angle == 0

         theme_obj
      }, label = "whole_theme") |> shiny::bindEvent(rotation_angle(), text_size(), legend(), grid_linewidth())



      # reactive for applying cosmetic settings to the plot object
      plt_by_module <- shiny::reactive({
         #print("plt_by_module running r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r")
         plt <- plt_by_app_creator()$plot

         plot_capabilities <- shiny::isolate(plt_capabilities())
         faceting_capabilities <- shiny::isolate(faceting_capabilities())
         flip <- flip_axis()
         theme <- whole_theme()

         if (!is.null(plot_capabilities) && length(plot_capabilities) > 0) {
            plt$layers <- ggplot_layers() # exchanging the plot layers with the new layers
         }

         plt <- plt + theme

         if (flip) plt <- plt + ggplot2::coord_flip()

         if (add_labs_descriptions()) {
            labels <- ggplot2::get_labs(plt)
            x_label <- labels[["x"]]
            y_label <- labels[["y"]]
            if (x_label %in% names(plt$data)) plt$labels$x <- names(get_columns_with_labels(plt$data, x_label))
            if (y_label %in% names(plt$data)) plt$labels$y <- names(get_columns_with_labels(plt$data, y_label))
         }

         # applying faceting cosmetic settings
         if (faceting_capabilities$active) {
            req(faceting_dimension_n() <= faceting_capabilities$amount_panels)
            req(facet_title_position())

            plt$facet$params$strip.position <- facet_title_position()
            plt$facet$params$labeller <- faceting_capabilities$choices_for_labeling[[facet_title_labelling()]]

            used_dimension <- faceting_capabilities$used_dimension
            dir <- faceting_capabilities$dir
            # cols and rows of the faceting can the opposite effect if the faceting direction (dir parameter) is "v"
            if (used_dimension == "cols") {
               if (dir == "h") {
                  plt$facet$params$ncol <- faceting_dimension_n()
                  plt$facet$params$nrow <- NULL
               } else {
                  plt$facet$params$nrow <- faceting_dimension_n()
                  plt$facet$params$ncol <- NULL
               }
            } else {
               if (dir == "h") {
                  plt$facet$params$nrow <- faceting_dimension_n()
                  plt$facet$params$ncol <- NULL
               } else {
                  plt$facet$params$ncol <- faceting_dimension_n()
                  plt$facet$params$nrow <- NULL
               }
            }

         }

         # updating the plot capability reactiveVal
         plt_capabs_with_current_values <- get_plot_capabilities(plt)
         plt_capabs_with_current_values <- plt_capabs_with_current_values$layer_capabilities
         shiny::isolate(capabs_of_current_plot(plt_capabs_with_current_values))

         plt
      }, label = "plt_by_module")


      # getting the scale capabilities
      scale_capabilities <- shiny::reactive({
         #print("scale_capabilities running r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r")
         req(plt_by_module())

         plt <- plt_by_module()
         res <- list()
         new_scales <- ggplot2::layer_scales(plt)
         added_scales <- FALSE

         if (!is.null(plt$scales$scales) && length(plt$scales$scales) > 0) added_scales <- TRUE # if app creator added scales himself, then no changes in the Cosmetic UI should be possible

         faceting_capabilities <- get_faceting_capabilities(plt)
         free_y <- faceting_capabilities$free_y
         free_x <- faceting_capabilities$free_x
         # because when free_y or free_x is used, a UI Element for setting the "global" axis breaks for all subplots makes no sense anymore
         if (!is.null(free_y) && free_y || !is.null(free_x) && free_x) {
            added_scales <- TRUE
         }

         scale_capabilities <- list(allow = !added_scales,
                                    y_scale = list(cont = FALSE, range = NULL),
                                    x_scale = list(cont = FALSE, range = NULL))

         if (shiny::isolate(coord_capabilities())) scale_capabilities$allow <- FALSE # if coord_polar is used, no scale changes in the UI should be possible

         # checking if the x and y axis are continuous scales
         if (scale_capabilities$allow) {
            if ("y" %in% names(new_scales)) {
               y_scale <- new_scales[["y"]]
               if (inherits(y_scale, "ScaleContinuous")) {
                  y_start <- y_scale$range$range[1]
                  y_end <- y_scale$range$range[2]
                  y_range <- y_end - y_start

                  if (y_range > 0) scale_capabilities$y_scale$cont <- TRUE
                  else scale_capabilities$y_scale$cont <- FALSE
                  scale_capabilities$y_scale$range <- y_range
               }
            }


            if ("x" %in% names(new_scales)) {
               x_scale <- new_scales[["x"]]
               if (inherits(x_scale, "ScaleContinuous")) {
                  x_start <- x_scale$range$range[1]
                  x_end <- x_scale$range$range[2]
                  x_range <- x_end - x_start
                  if (x_range > 0) scale_capabilities$x_scale$cont <- TRUE
                  else scale_capabilities$x_scale$cont <- FALSE
                  scale_capabilities$x_scale$range <- x_range
               }
            }
         }
         return(scale_capabilities)
      })



      # observer for updating the numeric inputs to set the tick interval on the axes
      scale_capabs_comp_obs <- shiny::reactiveVal(NULL)
      last_used_tick_amounts <- shiny::reactiveValues(x = NULL, y = NULL)
      shiny::observe({
         req(scale_capabilities())
         #print("OBS Scale Update running -o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o")

         scale_capabilities <- scale_capabilities()
         old_scale_capabs <- shiny::isolate(scale_capabs_comp_obs())

         scales_capabs_changed <- FALSE
         if (is.null(old_scale_capabs)) scales_capabs_changed <- TRUE
         else if (identical(scale_capabilities, old_scale_capabs)) scales_capabs_changed <- FALSE
         else scales_capabs_changed <- TRUE

         req(scales_capabs_changed) # only update the elements if the scales have changed

         if (scale_capabilities$y_scale$cont && scale_capabilities$allow) {
            shinyjs::show(id = "y_tick_interval")
            y_range <- scale_capabilities$y_scale$range


            tick_amount <- 6 # default value for the numericInput if the scale capabilities have changed. a default of 6 ticks per axis is used. Can be adjusted if an other default is desired.
            target_ticks_min <- 3 # minimum of ticks per axis that should be allowed
            target_ticks_max <- 30  # maximum of ticks per axis that should be allowed

            last_value_y <- shiny::isolate(input[["y_tick_interval"]])

            # getting the axis unit based values for the UI element based on the value range and default, minimum, and maximum of ticks that should be used
            ui_val <- nice_step(y_range / tick_amount)
            ui_min <- nice_step(y_range / target_ticks_max)
            ui_max <- nice_step(y_range / target_ticks_min)
            if (!is.null(last_value_y)) {
               if (last_value_y %% ui_min == 0 && (last_value_y >= ui_min && last_value_y <= ui_max)) ui_val <- last_value_y
            }

            if (shiny::isolate(r_values$scale_y$restoring)) {
               bm_val <- shiny::isolate(r_values$scale_y$val)
               if (!is.null(bm_val) && bm_val > 0) ui_val <- bm_val
               shiny::isolate(r_values$scale_y$restoring <- FALSE)
            }
            shiny::updateNumericInput(session = session, inputId = "y_tick_interval", step = ui_min, min = ui_min, max = ui_max, value = ui_val)
         } else {
            shinyjs::hide(id = "y_tick_interval") # hiding the UI element if y axis should not be adjusted
         }

         if (scale_capabilities$x_scale$cont && scale_capabilities$allow) {
            shinyjs::show(id = "x_tick_interval")
            x_range <- scale_capabilities$x_scale$range

            target_ticks_min <- 3
            target_ticks_max <- 30
            tick_amount <- 6

            ui_val <- nice_step(x_range / tick_amount)
            ui_min <- nice_step(x_range / target_ticks_max)
            ui_max <- nice_step(x_range / target_ticks_min)
            last_value_x <- shiny::isolate(input[["x_tick_interval"]])
            if (!is.null(last_value_x)) {
               if (last_value_x %% ui_min == 0 && (last_value_x >= ui_min && last_value_x <= ui_max)) {
                  ui_val <- last_value_x
               }
            }

            if (shiny::isolate(r_values$scale_x$restoring)) {
               bm_val <- shiny::isolate(r_values$scale_x$val)
               if (!is.null(bm_val) && bm_val > 0) ui_val <- bm_val
               shiny::isolate(r_values$scale_x$restoring <- FALSE)
            }
            shiny::updateNumericInput(session = session, inputId = "x_tick_interval", step = ui_min, min = ui_min, max = ui_max, value = ui_val)
         } else {
            shinyjs::hide(id = "x_tick_interval")
         }

         scale_capabs_comp_obs(scale_capabilities)
      })



      # applying the tick interval settings to the plot object
      scale_capabs_comp_r <- shiny::reactiveVal(NULL)
      plt_with_scales <- shiny::reactive({
         #print("plt_with_scales running r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r")
         req(plt_by_module())
         req(scale_capabilities())

         plt <- plt_by_module()
         scale_capabilities <- scale_capabilities()
         res <- list()

         old_scale_capabs <- shiny::isolate(scale_capabs_comp_r())
         scales_capabs_changed <- FALSE
         if (is.null(old_scale_capabs)) scales_capabs_changed <- TRUE
         else if (identical(scale_capabilities, old_scale_capabs)) scales_capabs_changed <- FALSE
         else scales_capabs_changed <- TRUE

         if (scale_capabilities$y_scale$cont && scale_capabilities$allow) {
            if (scales_capabs_changed) { # waiting for the UI to update if scale capabilities have changed
               y_range <- scale_capabilities$y_scale$range
               tick_amount <- 6
               target_ticks_min <- 3
               target_ticks_max <- 30

               ui_val <- nice_step(y_range / tick_amount)
               ui_min <- nice_step(y_range / target_ticks_max)
               ui_max <- nice_step(y_range / target_ticks_min)
               if (input[["y_tick_interval"]] %% ui_min == 0 && (input[["y_tick_interval"]] >= ui_min && input[["y_tick_interval"]] <= ui_max)) ui_val <- input[["y_tick_interval"]]

               req(input[["y_tick_interval"]] == ui_val) # waiting for UI to render
            }
            res_scale_cont_y <- ggplot2::scale_y_continuous(breaks = scales::breaks_width(input[["y_tick_interval"]])) # applying the cosmetic UI value
            res <- c(res, res_scale_cont_y)
         }
         if (scale_capabilities$x_scale$cont && scale_capabilities$allow) {
            if (scales_capabs_changed) { # waiting for the UI to update if scale capabilities have changed
               x_range <- scale_capabilities$x_scale$range
               tick_amount <- 6
               target_ticks_min <- 3
               target_ticks_max <- 30

               ui_val <- nice_step(x_range / tick_amount)
               ui_min <- nice_step(x_range / target_ticks_max)
               ui_max <- nice_step(x_range / target_ticks_min)
               if (input[["x_tick_interval"]] %% ui_min == 0 && (input[["x_tick_interval"]] >= ui_min && input[["x_tick_interval"]] <= ui_max)) ui_val <- input[["x_tick_interval"]]

               req(input[["x_tick_interval"]] == ui_val) # waiting for UI to render
            }
            res_scale_cont_x <- ggplot2::scale_x_continuous(breaks = scales::breaks_width(input[["x_tick_interval"]])) # applying the cosmetic UI value
            res <- c(res, res_scale_cont_x)
         }

         scale_capabs_comp_r(scale_capabilities)
         erg <- plt + res

         return(erg)
      })

      # -----------------------------------------------------------------------------------------------------------------------------


      # ------------------------------------------------------- Interactivity (ggiraph) logic ---------------------------------------
      # reactive for checkbox to enable / disable interactivity
      drilldown_and_tt_active <- shiny::reactive({
         #print("drilldown_and_tt_active running r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r")
         active <- input[["enable_drilldown_tt"]]
         return(active)
      })


      # reactive for exchanging ggplot2 layers with ggiraph layers
      plt_interactive_layers <- shiny::reactive({
         #print("plt_interactive_layers running r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r")
         ggplot_obj <- plt_with_scales()

         if (drilldown_and_tt_active()) {
            ggplot_obj <- substitute_with_interactive_layers(ggplot_obj = ggplot_obj, subjid_var = subjid_var)
         }

         return(ggplot_obj)
      }, label = "plt_interactive_layers") |> shiny::bindEvent(plt_with_scales(),
                                                               drilldown_and_tt_active(),
                                                               label = "plt_interactive_layers")



      # reactive for the selected element in the plot
      selected_element <- shiny::reactive({
         #print("selected_element running r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r")
         sel <- input$girafe_plot_selected
         if (shiny::isolate(r_values$selected_element$restoring)) {
            sel <- shiny::isolate(r_values$selected_element$value)
            shiny::isolate(r_values$selected_element$restoring <- FALSE)
         }
         return(sel)
      })


      last_selected_layer_pos <- shiny::reactiveVal(NULL)
      # preparation for the following observer
      selection_specs <- shiny::reactive({
         req(drilldown_and_tt_active())
         req(plt_interactive_layers())
         element_selection <- selected_element()
         #print("selection_specs running r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r")

         selected_layer_pos <- -1
         plt <- plt_interactive_layers()

         if (is.null(element_selection)) { # this means that either nothing has been selected yet or a selection has been actively deselected. element_selection should remain NULL in this case.
            last_sel_layer_pos <- shiny::isolate(last_selected_layer_pos())
            if (!is.null(last_sel_layer_pos) && last_sel_layer_pos <= length(plt$layers)) { # means, that a selection already existed, and there is still a layer with that position.
               selected_layer_pos <- last_sel_layer_pos
            } else { # nothing has been selected yet, or that there is no longer a layer
               selected_layer_pos <- -1
            }

         } else { # this means there's currently a selection (but don't know yet if it's still valid)
            selected_layer_pos <- extract_layer_pos(element_selection) # determine the Layer Position based on the dataid
            if (selected_layer_pos > length(plt$layers)) {
               selected_layer_pos <- -1 # there was an active selection, but it was lost because the layer no longer exists
               element_selection <- NULL
            }
         }



         if (selected_layer_pos > -1) { # means that there is currently a selection (but it's possible that this will become invalid if the old selected dataid is no longer in the layer with the new aggregation variables)
            built <- ggplot2::ggplot_build(plt)
            plt_built <- built$plot
            layer_built <- built$plot$layers[[selected_layer_pos]]
            available_aggregation_vars <- get_aggregation_vars_for_layer(built_plot = plt_built,
                                                                         built_layer = layer_built,
                                                                         subjid_var = subjid_var)
            available_aggregation_vars$for_dataid <- c("", available_aggregation_vars$for_dataid)
         } else {
            available_aggregation_vars <- NULL
         }

         shiny::isolate(last_selected_layer_pos(selected_layer_pos))
         res <- list(element_selection = element_selection,
                     position = selected_layer_pos, # this is the “Lazy” position. in other words, even if it is actively deselected, it remains the position
                     available_aggr_vars = available_aggregation_vars)
         return(res)
      }, label = "selection_specs") |> shiny::bindEvent(selected_element(),
                                                        plt_interactive_layers(), label = "selection_specs")




      old_ggiraph_selection_level <- shiny::reactiveVal(NULL)
      shiny::observe({
         req(drilldown_and_tt_active())
         #print("OBS for setting ggiraph_selection_level running -o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o")
         avail_aggr_vars_dataid <- selection_specs()$available_aggr_vars$for_dataid
         old_ggiraph_sel_lvl <- shiny::isolate(old_ggiraph_selection_level())

         if (!is.null(old_ggiraph_sel_lvl) && (all(old_ggiraph_sel_lvl %in% avail_aggr_vars_dataid))) {
            sel <- old_ggiraph_sel_lvl
            # selection didnt change, so trigger the selection level
            shiny::isolate(ggiraph_sel_trigger(ggiraph_sel_trigger() + 1L))
         } else {
            sel <- avail_aggr_vars_dataid
         }

         if (shiny::isolate(r_values$ggiraph_selection_level_update$restoring)) {
            sel <- shiny::isolate(r_values$ggiraph_selection_level_update$value)
         }


         shiny::updateSelectizeInput(session = session,
                                     inputId = "ggiraph_selection_level",
                                     choices = avail_aggr_vars_dataid,
                                     selected = sel)
      }, label = "OBS for ggiraph_selection_level") |> shiny::bindEvent(selection_specs(), label = "OBS for ggiraph_selection_level")



      ggiraph_sel_trigger <- shiny::reactiveVal(0L)
      ggiraph_selection_level <- shiny::reactive({
         req(drilldown_and_tt_active())
         req(plt_interactive_layers()) # adding dependency on plt_interactive_layers so that ggiraph_selection_level will also be invalidated (the following selected_layer_and_element is dependent on it anyways so it doesnt add unnecessary computations) so that the req in this reactive here is applied when plt_interactive_layers is changed (but not making it dependent on selection_specs because it would invalidate every time a user clicks)
         ggiraph_sel_trigger()
         #print("ggiraph_selection_level running r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r")
         sel <- c("", input[["ggiraph_selection_level"]]) # using "" because "" is always present in the available_aggr_vars for the data id to represent "no selection". Because the UI Input Element returns NULL if no selection is made.
         aggr_vars <- shiny::isolate(selection_specs()$available_aggr_vars$for_dataid)
         sel_pos <- shiny::isolate(selection_specs()$position)

         old_ggiraph_sel_lvl <- shiny::isolate(old_ggiraph_selection_level())
         if (is.null(old_ggiraph_sel_lvl) || (!all(old_ggiraph_sel_lvl %in% aggr_vars)))  {
            #message("NEW UPDATE ")
            if (shiny::isolate(r_values$ggiraph_selection_level_update$restoring)) {
               req(setequal(sel, shiny::isolate(r_values$ggiraph_selection_level_update$value)))
               shiny::isolate(r_values$ggiraph_selection_level_update$restoring <- FALSE)
            } else if (sel_pos > -1) {
               req(setequal(sel, aggr_vars))
            }
         } else {
            #message("NO NEW UPDATE")
         }

         if (is.null(aggr_vars)) {
            shiny::isolate(old_ggiraph_selection_level(NULL))
         } else {
            req(all(sel %in% c(aggr_vars, "")))
            shiny::isolate(old_ggiraph_selection_level(sel))
         }

         return(sel)
      }, label = "ggiraph_selection_level")





      selected_layer_and_element <- shiny::reactive({
         req(!is.null(ggiraph_selection_level()))
         #print("selected_layer_and_element running r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r")
         ggiraph_selection_level <- ggiraph_selection_level()
         plt <- plt_interactive_layers()
         selection_pos <- shiny::isolate(selection_specs()$position)
         sel_element <- shiny::isolate(selection_specs()$element_selection)

         if (selection_pos > -1) {
            plt_build <- ggplot2::ggplot_build(plt) # using ggplot_build() to make "computed_mapping" available
            selected_layer <- plt_build$plot$layers[[selection_pos]]
            tt_aggregation_vars <- selection_specs()$available_aggr_vars$for_tt

            geom_name <- get_layer_geom_name(selected_layer)
            replace_function <- switch(
               geom_name,
               geom_interactivepoint = replace_geom_point_with_interactive,
               geom_interactivebar = replace_geom_bar_with_interactive,
               geom_interactiveboxplot = replace_geom_boxplot_with_interactive,
               geom_interactiveline = replace_geom_line_with_interactive,
               geom_interactivestep = replace_geom_step_with_interactive,
               NULL
            )

            if (!is.null(replace_function)) {
               selected_layer <- replace_function(ggplot_layer = selected_layer,
                                                  ggplot_obj = plt_build$plot,
                                                  layer_position = selection_pos,
                                                  subjid_var = subjid_var,
                                                  cols_for_tt_aggregation = tt_aggregation_vars, # always show tooltip as granular as possible
                                                  cols_for_dataid_aggregation = ggiraph_selection_level)
            }


            if (is.null(sel_element) || !(sel_element %in% selected_layer$data$dataid)) {
               sel_element <- NULL
            }

         } else {
            selected_layer <- NULL
            sel_element <- NULL
         }


         res <- list(layer = selected_layer, element = sel_element)
         return(res)
      }, label = "selected_layer_and_element") |> shiny::bindEvent(ggiraph_selection_level(),
                                                                   plt_interactive_layers(),
                                                                   #selection_specs(),
                                                                   label = "selected_layer_and_element")



      selected_data <- shiny::reactive({
         req(shiny::isolate(selected_layer_and_element()))
         #print("selected_data running r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r")

         selected_element <- selected_element()
         selected_layer <- selected_layer_and_element()$layer

         if (is.null(selected_element)) {
            return(NULL)
         } else {
            sel_layer_data <- selected_layer$data

            if (!selected_element %in% sel_layer_data$dataid) return(NULL)

            filtered_layer_data <- sel_layer_data |>
               dplyr::filter(.data$dataid == selected_element) |>
               dplyr::select(-dplyr::any_of(c("dataid", "tt")))

            return(filtered_layer_data)
         }
      }, label = "selected_data") |> shiny::bindEvent(selected_layer_and_element(),
                                                      selected_element(),
                                                      label = "selected_data")





      output$drilldown_viewer <- DT::renderDataTable({
         req(selected_data())
         #print("renderDataTable running -o-o-o-o-o-o-o--oo-o-o-o-o--oo-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o")
         data <- selected_data()
         if (!is.null(on_sbj_click) && subjid_var %in% names(data)) {
            data[[subjid_var]] <- sprintf("<a title=\"Click for subject details\" href=\"\" onclick=\"Shiny.setInputValue('%s', '%s', {priority:'event'}); return false;\">%s</a>",
                                          session[["ns"]]("selected_subject_id"), data[[subjid_var]], data[[subjid_var]])
         }
         data <- rename_columns_with_labels(data)

         DT::datatable(data,
                       options = list(paging = FALSE),
                       style = "auto",
                       class = "display nowrap", # because without nowrap and with long descriptive column labels it looks uneven
                       fillContainer = TRUE,
                       escape = FALSE) # to make the links to papo work

      }) |> shiny::bindEvent(selected_data(), label = "renderDataTable")



      # for jumping to papo
      mod_return_value <- list()
      if (!is.null(on_sbj_click)) {
         shiny::observe({
            shiny::req(!is.null(input[["selected_subject_id"]]))
            on_sbj_click()
         })
         mod_return_value[["subj_id"]] <- shiny::reactive(input[["selected_subject_id"]])
      }



      # rendering the datatable title
      output[["datatable_title"]] <- shiny::renderUI({
         req(selected_data())

         #print("renderUI datatable_title running -o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o")
         sel <- shiny::isolate(selected_element())
         selected_dataset <- selected_data()
         label <- attributes(selected_dataset)$label
         layer_position <- extract_layer_pos(sel)

         sel_parts <- strsplit(sel, "\\|")[[1]]
         sel_parts <- sel_parts[sel_parts != ""]
         keys <- sub("=.*", "", sel_parts)
         values <- sub("^[^=]+=", "", sel_parts)
         data <- setNames(values, keys)
         data <- data[names(data) != "LAYER_POS"]

         if (shiny::isolate(identical(ggiraph_selection_level(), ""))) {
            col_text <- ""
         } else {
            col_text <-  paste0("with ", paste0("     '", names(data), " = ", data, "'       ", collapse = " and "))
         }
         text <- paste("All observations ", col_text)
         if (!is.null(label) && length(label) > 0) {
            text <- paste0(text, " in the dataset  '", label, "'")
         }

         res <- shiny::h3(text)
         message(res)
         return(res)
      }) |> shiny::bindEvent(selected_data(), label = "renderText")



      # Observer for hiding the other interactivity settings if the interactivity checkbox is disabled
      shiny::observe({
         #print("OBS for enabling interactivity elements -o-o-o-o--o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o")
         if (!drilldown_and_tt_active()) {
            shinyjs::hide("interactivity_options_div")
         } else {
            req(plt_as_girafe()) # only show the element when the plot is there to prevent showing a old choice in the UI Element for a short time
            shinyjs::show("interactivity_options_div")
            if (selection_specs()$position == -1) {
               shinyjs::show("iise")
               shinyjs::disable("interactivity_options_div")
            } else {
               shinyjs::hide("iise")
               shinyjs::enable("interactivity_options_div")
            }
         }
      })




      # reactive for specifying the plot height (cosmetic UI)
      plot_height <- shiny::reactive({
         #print("plot_height running r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r")
         height <- input[["plot_height"]]
         #print(paste0("Plot Height: ", height))
         height
      })



      # reactive for converting the ggplot2 plot into a ggiraph plot
      plt_as_girafe <- shiny::reactive({
         req(plot_height())
         req(plt_interactive_layers())
         #print("plt_as_girafe running r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r-r")

         res <- list(plot = NULL, selected_layer = NULL)

         plt <- plt_interactive_layers()
         enable_interactivity <- drilldown_and_tt_active()
         plot_height <- plot_height()
         user_opacity <- (input[["user_opacity"]] / 100) # divide by 100 because the UI Input returns values from 0 to 100 (and not 0 to 1) to show it with percentages
         user_saturation <- (input[["user_saturation"]] / 100) # -"-


         if (enable_interactivity) {
            ##print("interactivity mode in plt_as_girafe")
            selected_element <- shiny::isolate(selected_element())
            selected_layer <- selected_layer_and_element()$layer

            selected_layer_pos <- shiny::isolate(selection_specs()$position)

            if (!is.null(selected_element) && (!selected_element %in% selected_layer$data$dataid)) {
               #message("not in dataid anymore")
               selected_element <- c()
            }

            if (!is.null(selected_layer)) {
               plt$layers[[selected_layer_pos]] <- selected_layer
            }
            res$ggplot_plot <- plt
         } else {
            selected_element <- c()
         }

         ##print("SEL::::::")
         #print(selected_element)
         ggiraph_plt <- ggiraph::girafe(ggobj = plt, width_svg = 6, height_svg = 6 * plot_height,
                                        options = list(
                                           ggiraph::opts_zoom(min = 1, max = 10),
                                           ggiraph::opts_toolbar(position = "topright", fixed = TRUE),
                                           ggiraph::opts_tooltip(use_fill = TRUE,
                                                                 opacity = 0.85, offx = 20,
                                                                 delay_mouseout = 0,
                                                                 delay_mouseover = 0,
                                                                 css = "color: #ffffff;
                                                                 filter: brightness(110%) saturate(60%);
                                                                 border: 1px solid rgba(0,0,0,0.2);", # white tooltip text color.
                                           ),
                                           ggiraph::opts_sizing(rescale = TRUE),
                                           ggiraph::opts_hover(css = ""), # to not change the color in the hovered plot elements
                                           ggiraph::opts_hover_inv(css = paste0("opacity:", 0.5)),
                                           ggiraph::opts_selection_inv(css = ggiraph::girafe_css(css = paste0("filter: opacity(", user_opacity, ") brightness(1) saturate(", user_saturation, ");"),
                                                                                                 point = paste0("filter: opacity(", user_opacity, ") brightness(1) saturate(", user_saturation, ");"))),
                                           ggiraph::opts_selection(css = ggiraph::girafe_css(css = "filter: saturate(2);",
                                                                                              area = "filter: saturate(2);",
                                                                                              point = "filter: saturate(2);"
                                           ),
                                           type = "single",
                                           selected = selected_element)
                                        ))

         res$plot <- ggiraph_plt
         return(res)
      })




      # UI rendering for ggiraph plot
      output[["girafe_plot"]] <- ggiraph::renderGirafe({
         req(v_dataset_list())
         #print("renderGirafe running -o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-O-O-O-O-O-O-O-O-O-O-O-O-O-O-O-O-O-O-O-O-O-O-O-O-O-O-O")
         plt <- plt_as_girafe()$plot

         # Demonstration why cosmetic settings are necessary in some cases.
         # Start the mock app thesis_example_app():
         # - use SITEID for the x-axis; AEBODYSYS for grouping, and activate faceting.
         # Comment out "plt" and return "not_readable_ggiraph_plot instead
         # When doing this, no cosmetic settings are applied at all. This was used to create the Figure 3.16 in the thesis
         # plot_as_ggplot <- shiny::isolate(plt_by_app_creator()$plot)
         # not_readable_ggiraph_plot <- ggiraph::girafe(ggobj = plot_as_ggplot, width_svg = 6, height_svg = 3)
         # not_readable_ggiraph_plot

         plt
      }) |> shiny::bindEvent(plt_as_girafe(),
                             #v_dataset_list(),
                             label = "renderGirafe")



      # UI rendering for plotly plot
      output[["plotly_plot"]] <- plotly::renderPlotly({
         req(plt_by_app_creator()$class == "plotly")
         req(v_dataset_list())
         #print("renderPlotly running -o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-o-O-O-O-O-O-O-O-O-O-O-O-O-O-O-O-O-O-O-O-O-O-O-O-O-O-O-O")
         plt <- plt_by_app_creator()$plot
         plt
      }) |> shiny::bindEvent(plt_by_app_creator(),
                             label = "renderPlotly")



      return(mod_return_value) # for jumping to dv.papo
   })
}








#' Create an interactive dv.customplots module
#'
#' Creates a DaVinci module for displaying and interactively configuring a
#' user-supplied plotting function. The module obtains the required datasets
#' from the module manager, creates user interface controls for configurable
#' arguments of the plotting function, and updates the plot when the datasets
#' or selected settings change.
#' The module supports plots returned as ggplot or plotly objects.
#' For ggplot objects, additional controls for cosmetic settings, faceting,
#' axis configuration, tooltips, and drill-down selections may be provided
#' depending on the capabilities of the supplied plot.
#' @param module_id A non-empty character string identifying the module. The identifier must be unique within the application.
#' @param subjid_var A character string specifying the subject identifier variable used for tooltips and drill-down. Defaults to "USUBJID".
#' @param plot_function
#' A function that defines the use case-specific data preparation and plot construction.
#' The function must accept the datasets specified in dataset_names as named arguments.
#' The names of these dataset arguments must match the corresponding entries in dataset_names.
#' Additional function arguments represent aspects of the visualization that can be configured by the App User.
#' The module derives Shiny input elements from these arguments and passes the current input values to the function whenever the plot is generated.
#' Their default values define the initial visualization state and are used to determine the type and initial value of the generated input elements.
#' Therefore, every argument of plot_function, including dataset arguments, must have a default value.
#' The function is executed repeatedly with the currently filtered datasets and the current App User selections.
#' It may contain arbitrary use case-specific operations, including filtering, joining, transforming, or aggregating the supplied datasets, before constructing the plot.
#' The function must return a supported plot object. Currently supported return classes are ggplot2 and plotly.
#' Alternatively, the function may return a single character value containing an informative message.
#' In this case, the message is displayed to the App User instead of a plot.
#' This can be used to handle use case-specific invalid data states or combinations of configuration values
#' @param ui_args A named list used to customize the UI elements derived from the configurable arguments of plot_function.
#' Each list element configures one function argument and must be named after that argument.
#' Dataset arguments listed in dataset_names must not be configured through ui_args.
#' Each argument-specific list may contain the following fields:
#' * `label`: An optional character string specifying the displayed label.
#' * `limit_to`: An optional vector restricting dynamically derived choices.
#' * `dataset`: The name of the dataset from which choices are derived. Must be used when a column name is present in more than one dataset.
#' * `choices`: A vector explicitly defining the available choices. Must be used to specify choices if the corresponding default value does not correspond to a dataset column name or value.
#' * `multiple`: A logical value indicating whether multiple selections are allowed.
#' @param dataset_names A character vector containing the names of the datasets required by `plot_function`.
#' @param receiver_id An optional character string identifying a dv.papo instance used for subject-level drill-down navigation.
#' When a selected plot element produces a drill-down table containing the variable
#'  specified by `subjid_var`, its values are displayed as clickable links.
#'  Selecting a link opens the corresponding subject in the specified `dv.papo` module.
#'  Defaults to `NULL`, which disables this functionality.
#' @returns A DaVinci module definition represented as a list with the following components:
#' * ui: A function that creates the module user interface.
#' * server: A function that registers the module server logic with the module manager.
#' * module_id: The supplied module identifier.
#' * meta: Module metadata describing the datasets required by the module.
#' @export
#'
#' @examples see for example cqm_bar_chart_clean.R
mod_plots <- function(module_id,
                      subjid_var = "USUBJID",
                      plot_function,
                      ui_args = list(),
                      dataset_names,
                      receiver_id = NULL) {

   # Check validity of parameters
   mod <- list(
      ui = function(module_id = module_id, ui_elements_by_mod = ui_args, plt_function = plot_function) {
         plots_ui(module_id = module_id, app_creator_elements = names(formals(plt_function)))
      },
      server = function(afmm) {
         dataset_list <- shiny::reactive({
           afmm$filtered_dataset_list()[dataset_names]
           })

         # jumping to dv.papo
         on_sbj_click_fun <- NULL
         if (!is.null(receiver_id)) {
            if (!receiver_id %in% names(afmm$module_names)) {
               msg <- paste0("Jumping Feature to the Papo Module not possible because the receiver_id '",
                             receiver_id,
                             "' is not a used module_id")
               shiny::showNotification(msg, type = "warning", duration = 20)
            } else {
               on_sbj_click_fun <- function() afmm[["utils"]][["switch2mod"]](receiver_id)
            }
         }

         plots_server(
            module_id = module_id,
            subjid_var = subjid_var,
            dataset_list = dataset_list,
            dataset_names = dataset_names,
            plot_function = plot_function,
            ui_args = ui_args,
            on_sbj_click = on_sbj_click_fun
         )
      },
      module_id = module_id,
      meta = list(dataset_info = list(all = dataset_names))
   )
   return(mod)
}
