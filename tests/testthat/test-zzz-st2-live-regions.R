skip_if_not_shinytest2()

test_that("outputs respect live regions", {
  app <- launch_test_app(function() {
    library(shiny)

    ui <- fluidPage(
      tags$p(
        "Current result: ",
        textOutput("nested", inline = TRUE),
        `aria-live` = "polite",
        `aria-atomic` = "true"
      ),
      tags$div(
        `aria-live` = "off",
        textOutput("quiet")
      ),
      tags$div(
        `aria-live` = "polite",
        htmltools::tagAppendAttributes(
          textOutput("explicit"),
          `aria-live` = "assertive"
        )
      ),
      textOutput("standalone")
    )
    server <- function(input, output, session) {
      output$nested <- renderText("Nested")
      output$quiet <- renderText("Quiet")
      output$explicit <- renderText("Explicit")
      output$standalone <- renderText("Standalone")
    }
    shinyApp(ui, server)
  })

  app$wait_for_js("document.getElementById('nested').textContent === 'Nested'")
  expect_false(app$get_js("document.getElementById('nested').hasAttribute('aria-live')"))
  expect_false(app$get_js("document.getElementById('quiet').hasAttribute('aria-live')"))
  expect_identical(app$get_js("document.getElementById('explicit').getAttribute('aria-live')"), "assertive")
  expect_identical(app$get_js("document.getElementById('standalone').getAttribute('aria-live')"), "polite")
})
