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

test_that("only an empty block uiOutput() trades the page pulse for a spinner", {
  app <- launch_test_app(function() {
    library(shiny)

    ui <- fluidPage(
      useBusyIndicators(),
      busyIndicatorOptions(spinner_delay = "0s"),
      actionButton("go_empty", "Render into empty output"),
      uiOutput("empty_output"),
      actionButton("go_inline", "Render into inline output"),
      p("before ", uiOutput("inline_output", inline = TRUE), " after"),
      actionButton("go_populated", "Re-render populated output"),
      uiOutput("populated_output")
    )

    server <- function(input, output, session) {
      output$empty_output <- renderUI({
        if (input$go_empty == 0) {
          return(NULL)
        }
        Sys.sleep(0.5)
        div("now populated")
      })

      output$inline_output <- renderUI({
        if (input$go_inline == 0) {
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

  spinner_display <- function(id) {
    app$get_js(sprintf(
      "getComputedStyle(document.getElementById('%s'), '::after').display",
      id
    ))
  }
  pulse_display <- function() {
    app$get_js("getComputedStyle(document.documentElement, '::after').display")
  }
  # Use run_js() (not click()) to trigger the click without shinytest2 itself
  # blocking until the app goes idle again -- we need to observe the
  # transient "recalculating" state in between.
  start_recalculating <- function(button, id) {
    app$run_js(sprintf("document.getElementById('%s').click()", button))
    app$wait_for_js(sprintf(
      "document.documentElement.classList.contains('shiny-busy') &&
        document.getElementById('%s').classList.contains('recalculating')",
      id
    ))
  }
  wait_for_idle <- function() {
    app$wait_for_js("!document.documentElement.classList.contains('shiny-busy')")
  }

  start_recalculating("go_empty", "empty_output")
  expect_equal(spinner_display("empty_output"), "block")
  expect_equal(pulse_display(), "none")
  wait_for_idle()
  expect_equal(app$get_text("#empty_output"), "now populated")

  # An empty inline output has no width, so a spinner would cover the
  # surrounding text.
  start_recalculating("go_inline", "inline_output")
  expect_equal(spinner_display("inline_output"), "none")
  expect_false(identical(pulse_display(), "none"))
  wait_for_idle()

  start_recalculating("go_populated", "populated_output")
  expect_equal(spinner_display("populated_output"), "none")
  expect_false(identical(pulse_display(), "none"))
})
