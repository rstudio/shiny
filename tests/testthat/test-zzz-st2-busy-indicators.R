skip_if_not_shinytest2()
library(shinytest2)

test_that("an output waiting in a hidden tab doesn't hide the page pulse", {
  app <- launch_test_app(function() {
    library(shiny)

    ui <- fluidPage(
      useBusyIndicators(),
      numericInput("n", "n", 1),
      actionButton("slow", "Slow"),
      tabsetPanel(
        tabPanel("a", textOutput("txt")),
        tabPanel("b", "empty")
      )
    )
    server <- function(input, output, session) {
      output$txt <- renderText(paste("n is", input$n))
      observeEvent(input$slow, Sys.sleep(2))
    }
    shinyApp(ui, server)
  })

  # Hide the rendered output, then invalidate it. The server holds off
  # rendering until the tab is shown again, so the output stays labelled as
  # recalculating the whole time.
  app$run_js("document.querySelector('a[data-value=\"b\"]').click()")
  app$wait_for_js("Shiny.shinyapp.$inputValues['.clientdata_output_txt_hidden'] === true")
  app$set_inputs(n = 2)
  expect_true(app$get_js(
    "document.getElementById('txt').classList.contains('recalculating')"
  ))

  app$run_js("document.getElementById('slow').click()")
  app$wait_for_js("document.documentElement.classList.contains('shiny-busy')")
  pulse_display <- app$get_js(
    "getComputedStyle(document.documentElement, '::after').display"
  )
  expect_false(identical(pulse_display, "none"))
})

test_that("a visible output's spinner still replaces the page pulse", {
  app <- launch_test_app(function() {
    library(shiny)

    ui <- fluidPage(
      useBusyIndicators(),
      actionButton("slow", "Slow"),
      textOutput("txt")
    )
    server <- function(input, output, session) {
      output$txt <- renderText({
        if (input$slow > 0) Sys.sleep(2)
        paste("clicked", input$slow)
      })
    }
    shinyApp(ui, server)
  })

  app$run_js("document.getElementById('slow').click()")
  app$wait_for_js("document.getElementById('txt').classList.contains('recalculating')")
  expect_identical(
    app$get_js("getComputedStyle(document.documentElement, '::after').display"),
    "none"
  )
})

test_that("an empty uiOutput() shows a spinner, but a populated one does not", {
  app <- launch_test_app(function() {
    library(shiny)

    ui <- fluidPage(
      useBusyIndicators(),
      busyIndicatorOptions(spinner_delay = "0s"),
      actionButton("go_empty", "Render into empty output"),
      uiOutput("empty_output"),
      p("before ", uiOutput("inline_output", inline = TRUE), " after"),
      actionButton("go_populated", "Re-render populated output"),
      uiOutput("populated_output")
    )

    server <- function(input, output, session) {
      output$empty_output <- renderUI({
        if (is.null(input$go_empty) || input$go_empty == 0) {
          return(NULL)
        }
        Sys.sleep(0.5)
        div("now populated")
      })

      output$inline_output <- renderUI({
        if (is.null(input$go_empty) || input$go_empty == 0) {
          return(NULL)
        }
        Sys.sleep(0.5)
        "inline"
      })

      output$populated_output <- renderUI({
        input$go_populated
        Sys.sleep(0.5)
        div("populated ", input$go_populated)
      })
    }

    shinyApp(ui, server)
  })

  spinner_display_js <- "(id) => window.getComputedStyle(
    document.getElementById(id), '::after'
  ).display"

  # Use run_js() (not click()) to trigger the click without shinytest2 itself
  # blocking until the app goes idle again -- we need to observe the
  # transient "recalculating" state in between.
  app$run_js("document.getElementById('go_empty').click()")
  app$wait_for_js(
    "document.getElementById('empty_output').classList.contains('recalculating')"
  )
  # While an *empty* uiOutput() is recalculating, the spinner should show.
  expect_equal(
    app$get_js(sprintf("(%s)('empty_output')", spinner_display_js)),
    "block"
  )
  # ...but an empty inline one has no width, so a spinner would cover the
  # surrounding text.
  app$wait_for_js(
    "document.getElementById('inline_output').classList.contains('recalculating')"
  )
  expect_equal(
    app$get_js(sprintf("(%s)('inline_output')", spinner_display_js)),
    "none"
  )
  app$wait_for_js(
    "!document.getElementById('empty_output').classList.contains('recalculating')"
  )
  expect_equal(app$get_text("#empty_output"), "now populated")

  # Now that it's populated, re-rendering it should NOT show a spinner.
  app$run_js("document.getElementById('go_populated').click()")
  app$wait_for_js(
    "document.getElementById('populated_output').classList.contains('recalculating')"
  )
  expect_equal(
    app$get_js(sprintf("(%s)('populated_output')", spinner_display_js)),
    "none"
  )
})
