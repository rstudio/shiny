test_that("performance warning works", {
  pattern <- "consider using server-side selectize"

  expect_no_warning(selectInput("x", "x", as.character(1:999)))
  expect_no_warning(selectInput("x", "x", as.character(1:999), selectize = TRUE))
  expect_no_warning(selectInput("x", "x", as.character(1:999), selectize = FALSE))
  expect_no_warning(selectizeInput("x", "x", as.character(1:999)))

  expect_warning(selectInput("x", "x", as.character(1:1000)), pattern)
  expect_warning(selectInput("x", "x", as.character(1:1000), selectize = TRUE), pattern)
  expect_warning(selectInput("x", "x", as.character(1:1000), selectize = FALSE), pattern)
  expect_warning(selectizeInput("x", "x", as.character(1:1000)), pattern)
  expect_warning(selectInput("x", "x", as.character(1:2000)), pattern)
  expect_warning(selectInput("x", "x", as.character(1:2000), selectize = TRUE), pattern)
  expect_warning(selectInput("x", "x", as.character(1:2000), selectize = FALSE), pattern)
  expect_warning(selectizeInput("x", "x", as.character(1:2000)), pattern)

  session <- MockShinySession$new()

  expect_no_warning(updateSelectInput(session, "x", choices = as.character(1:999)))
  expect_no_warning(updateSelectizeInput(session, "x", choices = as.character(1:999)))
  expect_no_warning(updateSelectizeInput(session, "x", choices = as.character(1:999), server = FALSE))

  expect_warning(updateSelectInput(session, "x", choices = as.character(1:1000)), pattern)
  expect_warning(updateSelectizeInput(session, "x", choices = as.character(1:1000)), pattern)
  expect_warning(updateSelectizeInput(session, "x", choices = as.character(1:1000), server = FALSE), pattern)
  expect_warning(updateSelectInput(session, "x", choices = as.character(1:2000)), pattern)
  expect_warning(updateSelectizeInput(session, "x", choices = as.character(1:2000)), pattern)
  expect_warning(updateSelectizeInput(session, "x", choices = as.character(1:2000), server = FALSE), pattern)

  expect_no_warning(updateSelectizeInput(session, "x", choices = as.character(1:999), server = TRUE))
  expect_no_warning(updateSelectizeInput(session, "x", choices = as.character(1:1000), server = TRUE))
  expect_no_warning(updateSelectizeInput(session, "x", choices = as.character(1:2000), server = TRUE))
})


test_that("jqueryui is attached when drag_drop plugin is present", {
  x <- selectizeInput("test", "test", choices = 1:3, multiple = TRUE, options = list(plugins = "drag_drop"))
  deps <- htmltools::resolveDependencies(htmltools::htmlDependencies(x))
  expect_length(deps, 2)
  expect_setequal(
    vapply(deps, `[[`, character(1), "name"),
    c("selectize", "jqueryui")
  )
})


test_that("selectInput options are properly escaped", {
  si <- selectInput("quote", "Quote", list(
    "\"Separators\"" = list(
      "None" = "",
      "Double quote" = "\"",
      "Single quote" = "'"
    )
  ))

  si_str <- as.character(si)
  expect_match(si_str, "<option value=\"&quot;\">", fixed = TRUE, all = FALSE)
  expect_match(si_str, "<option value=\"&#39;\">", fixed = TRUE, all = FALSE)
  expect_match(si_str, "<optgroup label=\"&quot;Separators&quot;\">", fixed = TRUE, all = FALSE)
})


test_that("selectInputUI has a select at an expected location", {
  for (multiple in c(TRUE, FALSE)) {
    for (selected in list(NULL, "", "A")) {
      for (selectize in c(TRUE, FALSE)) {
        selectInputVal <- selectInput(
          inputId = "testId",
          label = "test label",
          choices = c("A", "B", "C"),
          selected = selected,
          multiple = multiple,
          selectize = selectize
        )
        # if this getter is changed, varSelectInput getter needs to be changed
        selectHtml <- selectInputVal$children[[2]]$children[[1]]
        expect_s3_class(selectHtml, "shiny.tag")
        expect_equal(selectHtml$name, "select")
        if (!is.null(selectHtml$attribs$class)) {
          expect_no_match(selectHtml$attribs$class, "symbol")
        }

        varSelectInputVal <- varSelectInput(
          inputId = "testId",
          label = "test label",
          data = data.frame(A = 1:2, B = 3:4, C = 5:6),
          selected = selected,
          multiple = multiple,
          selectize = selectize
        )
        # if this getter is changed, varSelectInput getter needs to be changed
        varSelectHtml <- varSelectInputVal$children[[2]]$children[[1]]
        expect_s3_class(varSelectHtml, "shiny.tag")
        expect_equal(varSelectHtml$name, "select")
        expect_match(varSelectHtml$attribs$class, "symbol", fixed = TRUE)
      }
    }
  }
})

test_that("selectInput(keepNA = TRUE) round-trips NA choices (#2884)", {
  choices <- list(A = "a", Missing = NA, Group = list(B = "b"))

  html <- format(selectInput("x", "x", choices, keepNA = TRUE))
  expect_match(html, "shiny-input-select-keepna", fixed = TRUE)
  expect_equal(lengths(regmatches(html, gregexpr('value=".shiny_NA_."', html, fixed = TRUE))), 1)
  expect_no_match(html, 'value="NA"', fixed = TRUE)

  # Default behavior is unchanged: NA becomes the string "NA"
  html_default <- format(selectInput("x", "x", choices))
  expect_match(html_default, 'value="NA"', fixed = TRUE)
  expect_no_match(html_default, "keepna", fixed = TRUE)

  handler <- function(val) applyInputHandler("x:shiny.selectKeepNA", val, NULL)
  expect_identical(handler(".shiny_NA_."), NA_character_)
  expect_identical(handler("a"), "a")
  expect_identical(handler(list("a", ".shiny_NA_.")), c("a", NA_character_))
  expect_null(handler(NULL))
  # An empty multi-select sends an empty array
  expect_null(handler(list()))
})

test_that("plain selectInput() values are not passed through an input handler", {
  # An empty multi-select sends NULL, which apps check with is.null()
  expect_null(applyInputHandler("x", NULL, NULL))
  expect_identical(applyInputHandler("x", list("a", "b"), NULL), c("a", "b"))
})
