skip_if_not_shinytest2()
library(shinytest2)

test_that("selectize option updates preserve selection", {
  app <- launch_test_app(function() {
    library(shiny)
    choices <- paste("Option", 1:3)
    ui <- fluidPage(
      selectizeInput("single", "Single", choices, selected = "Option 1"),
      selectizeInput("multi", "Multiple", choices,
        selected = c("Option 1", "Option 3"), multiple = TRUE
      ),
      actionButton("options", "Update options"),
      actionButton("select", "Update selection"),
      actionButton("items", "Update items")
    )
    server <- function(input, output, session) {
      observeEvent(input$options, {
        options <- list(placeholder = "Select an option")
        updateSelectizeInput(session, "single", options = options)
        updateSelectizeInput(session, "multi", options = options)
      })
      observeEvent(input$select, {
        updateSelectizeInput(session, "single",
          selected = "Option 2", options = list(placeholder = "Choose")
        )
      })
      observeEvent(input$items, {
        updateSelectizeInput(session, "single", options = list(items = list("Option 3")))
      })
    }
    shinyApp(ui, server)
  })

  app$run_js("document.getElementById('multi').selectize.setValue(['Option 2'])")
  app$wait_for_idle()
  expect_equal(app$get_value(input = "single"), "Option 1")
  expect_equal(app$get_value(input = "multi"), "Option 2")

  app$click("options")
  expect_equal(app$get_value(input = "single"), "Option 1")
  expect_equal(app$get_value(input = "multi"), "Option 2")
  expect_equal(
    app$get_js("document.getElementById('single').selectize.settings.placeholder"),
    "Select an option"
  )

  app$click("select")
  expect_equal(app$get_value(input = "single"), "Option 2")
  app$click("items")
  expect_equal(app$get_value(input = "single"), "Option 3")
})
