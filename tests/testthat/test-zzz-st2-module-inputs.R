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
    module_server <- function(id) {
      moduleServer(id, function(input, output, session) {
        output$echo <- renderText(input$choice)
      })
    }

    ui <- fluidPage(
      div(id = "container", module_ui("mod")),
      actionButton("recreate", "Recreate module")
    )
    server <- function(input, output, session) {
      module_server("mod")
      observeEvent(input$recreate, {
        removeUI("#mod-panel")
        session$destroy("mod")
        insertUI("#container", "beforeEnd", module_ui("mod"))
        module_server("mod")
      })
    }
    shinyApp(ui, server)
  })

  expect_identical(app$get_value(input = "mod-choice"), "a")

  app$run_js("
    window.choiceUpdates = 0;
    const sendInput = Shiny.shinyapp.sendInput;
    Shiny.shinyapp.sendInput = function(values) {
      if ('mod-choice' in values) window.choiceUpdates++;
      return sendInput.call(this, values);
    };
  ")
  app$run_js("$('#mod-choice').val('b').trigger('change')")
  app$wait_for_js("document.getElementById('mod-echo').textContent === 'b'")
  expect_identical(app$get_value(input = "mod-choice"), "b")
  app$run_js("$('#mod-choice').val('a').trigger('change')")
  app$wait_for_js("document.getElementById('mod-echo').textContent === 'a'")
  expect_equal(app$get_js("window.choiceUpdates"), 2)
  app$run_js("$('#mod-choice').trigger('change')")
  app$wait_for_idle()
  expect_equal(app$get_js("window.choiceUpdates"), 2)

  app$run_js("
    window.choiceBeforeRecreate = document.getElementById('mod-choice');
    document.getElementById('recreate').click();
  ")
  app$wait_for_js("(() => {
    const choice = document.querySelector('#mod-choice.shiny-bound-input');
    return choice !== null && choice !== window.choiceBeforeRecreate;
  })()")
  app$wait_for_idle()
  expect_identical(app$get_value(input = "mod-choice"), "a")
  expect_equal(app$get_js("window.choiceUpdates"), 3)
})
