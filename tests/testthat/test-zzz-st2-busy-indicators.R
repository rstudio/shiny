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
