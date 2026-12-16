test_that("The app's state is restored correctly after bookmarking" |>
            vdoc[["add_spec"]](specs$module_manager_integration),
          {

            # server-side bookmarks are saved next to the app; remove them when the test ends
            on.exit(unlink(test_path("apps/bookmarking_app/shiny_bookmarks"), recursive = TRUE), add = TRUE)

            app_bmk <- shinytest2::AppDriver$new(app_dir = test_path("apps/bookmarking_app"), name = "test_bookmarking")
            app_bmk$wait_for_idle()

            app_bmk$set_inputs(`mod-y_var` = "WEIGHT")
            app_bmk$set_inputs(`mod-sex_levels` = "F")
            app_bmk$set_inputs(`mod-add_points` = TRUE)
            app_bmk$wait_for_idle()

            app_bmk$run_js("document.getElementById('._bookmark_').click()")
            app_bmk$wait_for_idle()
            bmk_url <- app_bmk$get_js("document.querySelector('.modal-dialog textarea').value")

            app_rst <- shinytest2::AppDriver$new(app_dir = bmk_url, name = "test_restoring")
            app_rst$wait_for_idle()

            actual <- app_rst$get_values(input = c("mod-y_var", "mod-sex_levels", "mod-add_points"))[["input"]]
            expected <- list(`mod-add_points` = TRUE, `mod-sex_levels` = "F", `mod-y_var` = "WEIGHT")
            expect_identical(actual[order(names(actual))], expected)

            app_bmk$stop()
            app_rst$stop()
          })

