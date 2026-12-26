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


test_that("selectizeInput() preserves restored user-created values", {
  render_restored <- function(query, expr) {
    ctx <- RestoreContext$new(query)
    as.character(withRestoreContext(ctx, expr))
  }

  # Multiple selectize with empty choices and create = TRUE
  html <- render_restored(
    "?_inputs_&s=%5B%22a%22%2C%22b%22%5D",
    selectizeInput("s", "S", character(0), multiple = TRUE, options = list(create = TRUE))
  )
  expect_match(html, '<option value="a" selected>a</option>', fixed = TRUE)
  expect_match(html, '<option value="b" selected>b</option>', fixed = TRUE)
  expect_match(html, 'data-user-options="[&quot;a&quot;,&quot;b&quot;]"', fixed = TRUE)

  # Mixed existing named choices and newly created choices
  html_mixed <- render_restored(
    "?_inputs_&s=%5B%22keep%22%2C%22created%22%5D",
    selectizeInput(
      "s", "S", c("Keep" = "keep", "Other" = "other"),
      multiple = TRUE, options = list(create = TRUE)
    )
  )
  expect_match(html_mixed, '<option value="keep" selected>Keep</option>', fixed = TRUE)
  expect_match(html_mixed, '<option value="created" selected>created</option>', fixed = TRUE)
  expect_match(html_mixed, 'data-user-options="[&quot;created&quot;]"', fixed = TRUE)

  # Grouped choices with newly created choice
  html_grouped <- render_restored(
    "?_inputs_&s=%5B%22g1%22%2C%22created%22%5D",
    selectizeInput(
      "s", "S", list(G = c("g1", "g2")),
      multiple = TRUE, options = list(create = TRUE)
    )
  )
  expect_match(html_grouped, '<option value="g1" selected>g1</option>', fixed = TRUE)
  expect_match(html_grouped, '<option value="created" selected>created</option>', fixed = TRUE)
  expect_match(html_grouped, 'data-user-options="[&quot;created&quot;]"', fixed = TRUE)

  # Single selectize with create = TRUE and single-line or multi-line AsIs JS function
  for (create_fn in list(
    I("function(input) { return {value: input, label: input}; }"),
    I(c("function(input) {", "  return {value: input, label: input};", "}"))
  )) {
    html_single <- render_restored(
      "?_inputs_&s=%22custom%22",
      selectizeInput(
        "s", "S", character(0),
        multiple = FALSE,
        options = list(create = create_fn)
      )
    )
    expect_match(html_single, '<option value="custom" selected>custom</option>', fixed = TRUE)
    expect_match(html_single, 'data-user-options="[&quot;custom&quot;]"', fixed = TRUE)
  }

  # Empty string on single selectize is not added as a created option
  html_empty <- render_restored(
    "?_inputs_&s=%22%22",
    selectizeInput("s", "S", c("x", "y"), multiple = FALSE, options = list(create = TRUE))
  )
  expect_no_match(html_empty, '<option value=""', fixed = TRUE)
  expect_no_match(html_empty, "data-user-options", fixed = TRUE)

  # Missing restored values are not added when create is not enabled or falsy
  for (opts in list(
    NULL,
    list(create = FALSE),
    list(createOnBlur = TRUE),
    list(create = "false"),
    list(create = I("false")),
    list(create = I("null")),
    list(create = I("0")),
    list(create = I(""))
  )) {
    html_no_create <- render_restored(
      "?_inputs_&s=%22missing%22",
      selectizeInput("s", "S", c("x", "y"), multiple = TRUE, options = opts)
    )
    expect_no_match(html_no_create, '<option value="missing"', fixed = TRUE)
    expect_no_match(html_no_create, "data-user-options", fixed = TRUE)
  }

  # Without a restore context, explicit selected is not added to choices
  html_no_ctx <- as.character(
    selectizeInput("s", "S", character(0), selected = "a", multiple = TRUE, options = list(create = TRUE))
  )
  expect_no_match(html_no_ctx, '<option value="a"', fixed = TRUE)
  expect_no_match(html_no_ctx, "data-user-options", fixed = TRUE)

  # Non-character or NA values in a tampered bookmark URL are ignored
  for (bad_query in c("?_inputs_&s=123", "?_inputs_&s=%5B%22a%22%2Cnull%5D")) {
    html_bad <- render_restored(
      bad_query,
      selectizeInput("s", "S", character(0), multiple = TRUE, options = list(create = TRUE))
    )
    expect_no_match(html_bad, "<option ", fixed = TRUE)
    expect_no_match(html_bad, "data-user-options", fixed = TRUE)
  }

  # Special HTML characters are escaped in options
  html_special <- render_restored(
    "?_inputs_&s=%5B%22%3Ca%3E%22%5D",
    selectizeInput("s", "S", character(0), multiple = TRUE, options = list(create = TRUE))
  )
  expect_match(html_special, '<option value="&lt;a&gt;" selected>&lt;a&gt;</option>', fixed = TRUE)
  expect_match(html_special, 'data-user-options="[&quot;&lt;a&gt;&quot;]"', fixed = TRUE)
})
