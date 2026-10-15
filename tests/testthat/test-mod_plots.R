# tests/testthat/test-ui-rules.R

library(testthat)
library(shiny)
library(shinyjs)
library(dplyr)

# Assume these are sourced from your app code:
# source("R/ui_rules.R")  # get_ui_dependencies, evaluate_rules_for, get_choices_for, check_rule, etc.

# -----------------------------------------------------------------------------
# Helpers / mocks
# -----------------------------------------------------------------------------

make_fake_session <- function() {
  # Minimal mock session that accepts enable/disable and update calls without error
  structure(
    list(
      input = list(),
      allowReactive = function() NULL,
      onFlush = function(...) NULL,
      onEnded = function(...) NULL,
      setInputs = function(...) NULL,
      sendInputMessage = function(...) NULL,
      sendCustomMessage = function(...) NULL,
      sendInsertUI = function(...) NULL,
      sendRemoveUI = function(...) NULL,
      sendResponse = function(...) NULL,
      sendWarning = function(...) NULL,
      registerInputHandler = function(...) NULL,
      dynamic = FALSE,
      testing = FALSE
    ),
    class = "shiny.session"
  )
}

make_reactive_inputs <- function(datasets, server_input = list()) {
  list(
    datasets = datasets,
    server_input = server_input
  )
}

make_simple_dataset <- function() {
  # A small data.frame with mixed types for column-selection rules
  data.frame(
    num1 = c(1, 2, 3),
    num2 = c(4, 5, 6),
    char1 = c("a", "b", "c"),
    char2 = c("x", "y", "z"),
    stringsAsFactors = FALSE
  )
}

make_app_creator_ui_simple <- function() {
  # Minimal UI definition to test get_ui_dependencies
  list(
    list(
      ui_id = "select_var",
      element_type = "select",
      rules = list(
        list(
          type = "prepared_column_selection",
          reactive_sources = list(dataset = "df1"),
          datatype_for_col = "numeric",
          limit_to = NULL
        )
      )
    ),
    list(
      ui_id = "select_level",
      element_type = "select",
      rules = list(
        list(
          type = "prepared_levels_selection",
          reactive_sources = list(dataset = "df1"),
          static_sources = list(column = "char1"),
          limit_to = NULL
        )
      )
    ),
    list(
      ui_id = "static_input",
      element_type = "text",
      rules = NULL  # no rules -> should be skipped
    )
  )
}

# -----------------------------------------------------------------------------
# get_ui_dependencies
# -----------------------------------------------------------------------------

test_that("get_ui_dependencies builds dependency lists correctly", {
  app_ui <- make_app_creator_ui_simple()
  res <- get_ui_dependencies(app_ui)

  expect_type(res, "list")
  expect_named(res, c("dependency_by_target", "dependency_by_source"))

  dep_target <- res$dependency_by_target
  dep_source <- res$dependency_by_source

  # select_var depends on df1 (from prepared_column_selection)
  expect_true("df1" %in% dep_target[["select_var"]])

  # select_level depends on df1 (from prepared_levels_selection)
  expect_true("df1" %in% dep_target[["select_level"]])

  # static_input has no rules -> should not appear in dependency_by_target
  expect_false("static_input" %in% names(dep_target))

  # Inverted mapping: df1 should point to both select_var and select_level
  expect_true(all(c("select_var", "select_level") %in% dep_source[["df1"]]))
})

test_that("get_ui_dependencies handles empty UI", {
  app_ui <- list()
  res <- get_ui_dependencies(app_ui)

  expect_equal(res$dependency_by_target, list())
  expect_equal(res$dependency_by_source, list())
})

test_that("get_ui_dependencies handles UI with only elements without rules", {
  app_ui <- list(
    list(ui_id = "a", element_type = "text", rules = NULL),
    list(ui_id = "b", element_type = "numeric", rules = NULL)
  )
  res <- get_ui_dependencies(app_ui)

  expect_equal(res$dependency_by_target, list())
  expect_equal(res$dependency_by_source, list())
})

# -----------------------------------------------------------------------------
# get_choices_for
# -----------------------------------------------------------------------------

test_that("get_choices_for returns numeric columns for prepared_column_selection", {
  ds <- make_simple_dataset()
  datasets <- list(df1 = ds)

  element <- list(
    ui_id = "select_var",
    element_type = "select",
    rules = list(
      list(
        type = "prepared_column_selection",
        reactive_sources = list(dataset = "df1"),
        datatype_for_col = "numeric",
        limit_to = NULL
      )
    )
  )

  choices <- get_choices_for(element, datasets)
  expect_equal(choices, c("num1", "num2"))
})

test_that("get_choices_for respects limit_to for prepared_column_selection", {
  ds <- make_simple_dataset()
  datasets <- list(df1 = ds)

  element <- list(
    ui_id = "select_var",
    element_type = "select",
    rules = list(
      list(
        type = "prepared_column_selection",
        reactive_sources = list(dataset = "df1"),
        datatype_for_col = "numeric",
        limit_to = c("num1")
      )
    )
  )

  choices <- get_choices_for(element, datasets)
  expect_equal(choices, "num1")
})

test_that("get_choices_for returns unique levels for prepared_levels_selection", {
  ds <- make_simple_dataset()
  datasets <- list(df1 = ds)

  element <- list(
    ui_id = "select_level",
    element_type = "select",
    rules = list(
      list(
        type = "prepared_levels_selection",
        reactive_sources = list(dataset = "df1"),
        static_sources = list(column = "char1"),
        limit_to = NULL
      )
    )
  )

  choices <- get_choices_for(element, datasets)
  expect_equal(sort(choices), sort(c("a", "b", "c")))
})

test_that("get_choices_for respects limit_to for prepared_levels_selection", {
  ds <- make_simple_dataset()
  datasets <- list(df1 = ds)

  element <- list(
    ui_id = "select_level",
    element_type = "select",
    rules = list(
      list(
        type = "prepared_levels_selection",
        reactive_sources = list(dataset = "df1"),
        static_sources = list(column = "char1"),
        limit_to = c("a", "x")  # only "a" exists in char1
      )
    )
  )

  choices <- get_choices_for(element, datasets)
  expect_equal(choices, "a")
})

# -----------------------------------------------------------------------------
# check_rule (prepared_levels_selection)
# -----------------------------------------------------------------------------

test_that("check_rule detects invalid value for prepared_levels_selection", {
  ds <- make_simple_dataset()
  datasets <- list(df1 = ds)

  rule <- list(
    type = "prepared_levels_selection",
    reactive_sources = list(dataset = "df1"),
    static_sources = list(column = "char1"),
    limit_to = NULL
  )

  session <- make_fake_session()
  server_input <- list(select_level = "z")  # "z" not in char1
  reactive_inputs <- make_reactive_inputs(datasets, server_input)

  changed <- check_rule(
    target_id = "select_level",
    rule = rule,
    target_type = "select",
    default_value = NULL,
    session = session,
    reactive_inputs = reactive_inputs,
    apply_updates = FALSE  # we just check detection, not UI updates
  )

  expect_true(changed)
})

test_that("check_rule does not flag valid value for prepared_levels_selection", {
  ds <- make_simple_dataset()
  datasets <- list(df1 = ds)

  rule <- list(
    type = "prepared_levels_selection",
    reactive_sources = list(dataset = "df1"),
    static_sources = list(column = "char1"),
    limit_to = NULL
  )

  session <- make_fake_session()
  server_input <- list(select_level = "a")  # valid
  reactive_inputs <- make_reactive_inputs(datasets, server_input)

  changed <- check_rule(
    target_id = "select_level",
    rule = rule,
    target_type = "select",
    default_value = NULL,
    session = session,
    reactive_inputs = reactive_inputs,
    apply_updates = FALSE
  )

  expect_false(changed)
})

test_that("check_rule handles NULL old_value for prepared_levels_selection", {
  ds <- make_simple_dataset()
  datasets <- list(df1 = ds)

  rule <- list(
    type = "prepared_levels_selection",
    reactive_sources = list(dataset = "df1"),
    static_sources = list(column = "char1"),
    limit_to = NULL
  )

  session <- make_fake_session()
  server_input <- list(select_level = NULL)
  reactive_inputs <- make_reactive_inputs(datasets, server_input)

  changed <- check_rule(
    target_id = "select_level",
    rule = rule,
    target_type = "select",
    default_value = NULL,
    session = session,
    reactive_inputs = reactive_inputs,
    apply_updates = FALSE
  )

  expect_true(changed)
})

test_that("check_rule respects limit_to for prepared_levels_selection", {
  ds <- make_simple_dataset()
  datasets <- list(df1 = ds)

  rule <- list(
    type = "prepared_levels_selection",
    reactive_sources = list(dataset = "df1"),
    static_sources = list(column = "char1"),
    limit_to = c("a", "b")  # "c" is excluded
  )

  session <- make_fake_session()
  server_input <- list(select_level = "c")  # was valid in data, but not allowed by limit_to
  reactive_inputs <- make_reactive_inputs(datasets, server_input)

  changed <- check_rule(
    target_id = "select_level",
    rule = rule,
    target_type = "select",
    default_value = NULL,
    session = session,
    reactive_inputs = reactive_inputs,
    apply_updates = FALSE
  )

  expect_true(changed)
})

# -----------------------------------------------------------------------------
# check_rule (prepared_column_selection)
# -----------------------------------------------------------------------------

test_that("check_rule detects invalid column for prepared_column_selection", {
  ds <- make_simple_dataset()
  datasets <- list(df1 = ds)

  rule <- list(
    type = "prepared_column_selection",
    reactive_sources = list(dataset = "df1"),
    datatype_for_col = "numeric",
    limit_to = NULL
  )

  session <- make_fake_session()
  server_input <- list(select_var = "char1")  # not numeric
  reactive_inputs <- make_reactive_inputs(datasets, server_input)

  changed <- check_rule(
    target_id = "select_var",
    rule = rule,
    target_type = "select",
    default_value = NULL,
    session = session,
    reactive_inputs = reactive_inputs,
    apply_updates = FALSE
  )

  expect_true(changed)
})

test_that("check_rule does not flag valid column for prepared_column_selection", {
  ds <- make_simple_dataset()
  datasets <- list(df1 = ds)

  rule <- list(
    type = "prepared_column_selection",
    reactive_sources = list(dataset = "df1"),
    datatype_for_col = "numeric",
    limit_to = NULL
  )

  session <- make_fake_session()
  server_input <- list(select_var = "num1")  # valid numeric
  reactive_inputs <- make_reactive_inputs(datasets, server_input)

  changed <- check_rule(
    target_id = "select_var",
    rule = rule,
    target_type = "select",
    default_value = NULL,
    session = session,
    reactive_inputs = reactive_inputs,
    apply_updates = FALSE
  )

  expect_false(changed)
})

test_that("check_rule respects limit_to for prepared_column_selection", {
  ds <- make_simple_dataset()
  datasets <- list(df1 = ds)

  rule <- list(
    type = "prepared_column_selection",
    reactive_sources = list(dataset = "df1"),
    datatype_for_col = "numeric",
    limit_to = c("num1")  # num2 excluded
  )

  session <- make_fake_session()
  server_input <- list(select_var = "num2")  # valid type but not in limit_to
  reactive_inputs <- make_reactive_inputs(datasets, server_input)

  changed <- check_rule(
    target_id = "select_var",
    rule = rule,
    target_type = "select",
    default_value = NULL,
    session = session,
    reactive_inputs = reactive_inputs,
    apply_updates = FALSE
  )

  expect_true(changed)
})

# -----------------------------------------------------------------------------
# evaluate_rules_for (integration-style checks)
# -----------------------------------------------------------------------------

test_that("evaluate_rules_for detects change when rule invalidates value", {
  ds <- make_simple_dataset()
  datasets <- list(df1 = ds)

  element <- list(
    ui_id = "select_level",
    element_type = "select",
    rules = list(
      list(
        type = "prepared_levels_selection",
        reactive_sources = list(dataset = "df1"),
        static_sources = list(column = "char1"),
        limit_to = NULL
      )
    )
  )

  session <- make_fake_session()
  server_input <- list(select_level = "z")  # invalid
  reactive_inputs <- make_reactive_inputs(datasets, server_input)

  changed <- evaluate_rules_for(
    element = element,
    session = session,
    reactive_inputs = reactive_inputs,
    default_value = NULL,
    apply_updates = FALSE
  )

  expect_true(changed)
})

test_that("evaluate_rules_for returns FALSE when all rules keep value valid", {
  ds <- make_simple_dataset()
  datasets <- list(df1 = ds)

  element <- list(
    ui_id = "select_var",
    element_type = "select",
    rules = list(
      list(
        type = "prepared_column_selection",
        reactive_sources = list(dataset = "df1"),
        datatype_for_col = "numeric",
        limit_to = NULL
      )
    )
  )

  session <- make_fake_session()
  server_input <- list(select_var = "num1")  # valid
  reactive_inputs <- make_reactive_inputs(datasets, server_input)

  changed <- evaluate_rules_for(
    element = element,
    session = session,
    reactive_inputs = reactive_inputs,
    default_value = NULL,
    apply_updates = FALSE
  )

  expect_false(changed)
})

# -----------------------------------------------------------------------------
# freeze_with_reason / unfreeze (basic smoke tests)
# -----------------------------------------------------------------------------

test_that("freeze_with_reason and unfreeze run without error", {
  # These rely on shinyjs; in a real app you’d have shinyjs initialized.
  # Here we just ensure they call shinyjs::disable/enable with a string id.
  expect_silent(freeze_with_reason("test_id", "some reason"))
  expect_silent(unfreeze("test_id"))
})
