skip_if_not_shinytest2()

test_that("HTML outputs inside boxless containers are suspended in hidden tabs", {
  app <- launch_test_app(function() {
    library(shiny)

    ui <- bslib::page_fixed(
      numericInput("n", "Number", 1),
      bslib::navset_tab(
        bslib::nav_panel("empty"),
        bslib::nav_panel(
          "output",
          div(
            style = "display: contents;",
            div(style = "display: contents;", uiOutput("value"))
          )
        )
      )
    )
    server <- function(input, output, session) {
      output$value <- renderUI(div(as.character(input$n)))
    }
    shinyApp(ui, server)
  })

  app$run_js("document.querySelector('.nav-link[data-value=\"output\"]').click()")
  app$wait_for_js("document.getElementById('value').textContent === '1'")
  app$wait_for_idle()
  app$run_js("document.querySelector('.nav-link[data-value=\"empty\"]').click()")
  app$wait_for_js(
    "Shiny.shinyapp.$inputValues['.clientdata_output_value_hidden'] === true"
  )

  app$set_inputs(n = 2, wait_ = FALSE)
  app$wait_for_js(
    "document.getElementById('value').classList.contains('recalculating')"
  )
  expect_equal(app$get_text("#value"), "1")

  app$run_js("document.querySelector('.nav-link[data-value=\"output\"]').click()")
  app$wait_for_js("document.getElementById('value').textContent === '2'")
})
