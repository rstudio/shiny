# For issue #4281: `datesdisabled` silently did nothing when `format` was
# not the default `yyyy-mm-dd`, because it was rendered as a
# `data-date-*`-prefixed attribute, which bootstrap-datepicker picks up
# automatically and parses using the (possibly non-default) display format.
# `min`/`max` avoid this by using plain `data-min-date`/`data-max-date`
# attributes instead; `datesdisabled` should do the same.

test_that("dateInput() datesdisabled attribute is not consumed by bootstrap-datepicker's own data-date-* parsing", {
  input_attribs <- function(...) {
    tag <- dateInput(...)
    input_tag <- tag$children[[2]]
    input_tag$attribs
  }

  attribs <- input_attribs(
    "date8", "Date:",
    value = "2012-02-29",
    format = "dd/mm/yyyy",
    datesdisabled = c("2012-03-01", "2012-03-02")
  )

  # Must NOT use the `data-date-` prefix -- that's reserved for options that
  # bootstrap-datepicker parses itself using the display `format`.
  expect_null(attribs[["data-date-dates-disabled"]])

  # Instead, datesdisabled should be sent as plain yyyy-mm-dd strings (like
  # min/max), for the client-side binding to convert before handing off to
  # bootstrap-datepicker, regardless of the display `format`.
  expect_identical(
    unclass(attribs[["data-dates-disabled"]]),
    as.character(jsonlite::toJSON(c("2012-03-01", "2012-03-02")))
  )

  # Same JSON payload no matter what `format` is used for display.
  attribs_default_format <- input_attribs(
    "date8", "Date:",
    value = "2012-02-29",
    datesdisabled = c("2012-03-01", "2012-03-02")
  )
  expect_identical(
    attribs[["data-dates-disabled"]],
    attribs_default_format[["data-dates-disabled"]]
  )
})

test_that("dateInput() omits the datesdisabled attribute when unused", {
  tag <- dateInput("date8", "Date:")
  input_tag <- tag$children[[2]]

  expect_null(input_tag$attribs[["data-dates-disabled"]])
})

test_that("dateInput() datesdisabled accepts Date objects", {
  tag <- dateInput(
    "date8", "Date:",
    format = "dd/mm/yyyy",
    datesdisabled = as.Date(c("2012-03-01", "2012-03-02"))
  )
  input_tag <- tag$children[[2]]

  expect_identical(
    unclass(input_tag$attribs[["data-dates-disabled"]]),
    as.character(jsonlite::toJSON(c("2012-03-01", "2012-03-02")))
  )
})

test_that("unminified datepicker also loads its locales (#4439)", {
  withr::local_options(shiny.minified = TRUE)
  expect_equal(datePickerScripts(), "js/bootstrap-datepicker.min.js")

  withr::local_options(shiny.minified = FALSE)
  scripts <- datePickerScripts()
  expect_equal(scripts[1], "js/bootstrap-datepicker.js")
  expect_true("js/locales/bootstrap-datepicker.de.min.js" %in% scripts)
  expect_true(all(file.exists(
    system_file("www/shared/datepicker", scripts, package = "shiny")
  )))
})

test_that("dateInput() and dateRangeInput() pass minviewmode/maxviewmode to the datepicker (#1365)", {
  attribs <- dateInput("d", "d", minviewmode = "months", maxviewmode = "decades")$children[[2]]$attribs
  expect_identical(attribs[["data-date-min-view-mode"]], "months")
  expect_identical(attribs[["data-date-max-view-mode"]], "decades")

  range_inputs <- tagQuery(dateRangeInput("r", "r", minviewmode = "years"))$find("input")$selectedTags()
  expect_length(range_inputs, 2)
  for (input in range_inputs) {
    expect_identical(input$attribs[["data-date-min-view-mode"]], "years")
    expect_identical(input$attribs[["data-date-max-view-mode"]], "centuries")
  }

  expect_error(dateInput("d", "d", minviewmode = "month"))
  expect_error(dateRangeInput("r", "r", maxviewmode = "year"))
})

test_that("minviewmode/maxviewmode don't shift existing positional arguments", {
  for (f in list(dateInput, dateRangeInput)) {
    args <- names(formals(f))
    expect_identical(utils::tail(args, 2), c("minviewmode", "maxviewmode"))
  }
})
