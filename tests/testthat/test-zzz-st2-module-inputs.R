skip_if_not_shinytest2()

test_that("recreated modules send unchanged input defaults", {
  app <- launch_test_app(function() {
    library(shiny)

    module_ui <- function(id) {
      ns <- NS(id)
      div(
        id = ns("panel"),
        selectInput(ns("choice"), "Choice", c("a", "b"), selectize = FALSE),
        textOutput(ns("echo"))
      )
    }
    module_server <- function(id, generation) {
      force(generation)
      moduleServer(id, function(input, output, session) {
        output$echo <- renderText(paste0(
          generation, ":", if (is.null(input$choice)) "missing" else input$choice
        ))
      })
    }

    ui <- fluidPage(
      div(id = "container", module_ui("mod")),
      actionButton("recreate", "Recreate module")
    )
    server <- function(input, output, session) {
      module_server("mod", 0L)
      observeEvent(input$recreate, {
        removeUI("#mod-panel")
        session$destroy("mod")
        insertUI("#container", "beforeEnd", module_ui("mod"))
        module_server("mod", input$recreate)
      })
    }
    shinyApp(ui, server)
  })

  expect_identical(app$get_value(output = "mod-echo"), "0:a")

  app$run_js("
    window.choiceUpdates = 0;
    const sendInput = Shiny.shinyapp.sendInput;
    Shiny.shinyapp.sendInput = function(values) {
      if ('mod-choice' in values) window.choiceUpdates++;
      return sendInput.call(this, values);
    };
  ")
  app$run_js("$('#mod-choice').val('b').trigger('change')")
  app$wait_for_js("document.getElementById('mod-echo').textContent === '0:b'")
  expect_identical(app$get_value(output = "mod-echo"), "0:b")
  app$run_js("$('#mod-choice').val('a').trigger('change')")
  app$wait_for_js("document.getElementById('mod-echo').textContent === '0:a'")
  expect_equal(app$get_js("window.choiceUpdates"), 2)
  app$run_js("$('#mod-choice').trigger('change')")
  app$wait_for_idle()
  expect_equal(app$get_js("window.choiceUpdates"), 2)

  app$click("recreate")
  app$wait_for_js("document.getElementById('mod-echo')?.textContent.startsWith('1:')")
  app$wait_for_idle()
  expect_identical(app$get_value(output = "mod-echo"), "1:a")
  expect_equal(app$get_js("window.choiceUpdates"), 3)
})
