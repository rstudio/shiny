skip_if_not_shinytest2()

test_that("Bootstrap 3 keyboard focus skips panels that start with a control", {
  app <- launch_test_app(function() {
    library(shiny)
    shinyApp(
      fluidPage(tabsetPanel(
        id = "panels",
        tabPanel(
          "Controls",
          value = "controls",
          tabindex = "-1",
          tags$div(
            tags$span(style = "display: none;", "Hidden introduction"),
            actionButton("first", "First action")
          )
        ),
        tabPanel(
          "Text",
          value = "text",
          tags$p("These instructions should be reachable before the action."),
          actionButton("second", "Second action")
        ),
        tabPanel("Empty", value = "empty")
      )),
      function(input, output, session) {}
    )
  })

  input <- app$get_chromote_session()$Input
  press_key <- function(key, virtual_key, modifiers = 0L) {
    for (event in c("keyDown", "keyUp")) {
      input$dispatchKeyEvent(
        event,
        key = key,
        code = key,
        windowsVirtualKeyCode = virtual_key,
        modifiers = modifiers
      )
    }
  }
  active <- function() {
    app$get_js("document.activeElement.dataset.value || document.activeElement.id")
  }
  panel_indices <- function() {
    unlist(app$get_js("Array.from(document.querySelectorAll('.tab-pane'), x => x.tabIndex)"))
  }

  expect_equal(panel_indices(), c(-1, -1, -1))
  press_key("Tab", 9L)
  expect_identical(active(), "controls")
  press_key("Tab", 9L)
  expect_identical(active(), "first")
  press_key("Tab", 9L, modifiers = 8L)
  expect_identical(active(), "controls")
  press_key("ArrowRight", 39L)
  expect_identical(active(), "text")
  expect_equal(panel_indices(), c(-1, 0, -1))
  press_key("Tab", 9L)
  expect_identical(active(), "text")
  expect_identical(app$get_js("document.activeElement.getAttribute('role')"), "tabpanel")
  press_key("Tab", 9L)
  expect_identical(active(), "second")

  app$run_js("document.querySelector('#panels a[data-value=text]').focus()")
  press_key("ArrowRight", 39L)
  expect_identical(active(), "empty")
  expect_equal(panel_indices(), c(-1, -1, 0))
  press_key("Tab", 9L)
  expect_identical(active(), "empty")
  expect_identical(app$get_js("document.activeElement.getAttribute('role')"), "tabpanel")

  app$run_js("document.querySelector('#panels a[data-value=controls]').click()")
  expect_equal(panel_indices(), c(-1, -1, -1))
  app$run_js("document.querySelector('#first').before(document.createTextNode('New instructions '))")
  app$run_js("document.querySelector('#panels a[data-value=controls]').focus()")
  press_key("Tab", 9L)
  expect_identical(app$get_js("document.activeElement.getAttribute('role')"), "tabpanel")
})
