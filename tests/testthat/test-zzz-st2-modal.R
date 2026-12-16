skip_if_not_shinytest2()

test_that("replacing an opening Bootstrap 5 dialog leaves one dialog", {
  app <- launch_test_app(function() {
    library(shiny)

    ui <- fluidPage(
      theme = bslib::bs_theme(version = 5),
      actionButton("show_dialogs", "Show dialogs"),
      actionButton("replace_dialog", "Replace dialog")
    )
    server <- function(input, output, session) {
      observeEvent(input$show_dialogs, {
        for (i in 1:3) {
          showModal(modalDialog(title = paste("Dialog", i)))
        }
      })
      observeEvent(input$replace_dialog, {
        showModal(modalDialog(title = "Replacement"))
      })
    }
    shinyApp(ui, server)
  })

  app$run_js(
    "document.addEventListener('shown.bs.modal', (event) => {
      window.lastShownDialog = event.target.querySelector('.modal-title').textContent;
    });"
  )
  app$click("show_dialogs")
  app$wait_for_js("window.lastShownDialog === 'Dialog 3'")

  expect_equal(app$get_js("document.querySelectorAll('#shiny-modal').length"), 1)
  expect_equal(app$get_js("document.querySelectorAll('.modal-backdrop').length"), 1)

  app$run_js(
    "document.addEventListener('hide.bs.modal', (event) => {
      event.preventDefault();
      window.hideCanceled = true;
    }, { once: true });
    document.getElementById('replace_dialog').click();"
  )
  app$wait_for_js("window.hideCanceled === true")
  expect_identical(app$get_js("document.querySelector('.modal-title').textContent"), "Dialog 3")
  expect_equal(app$get_js("document.querySelectorAll('.modal-backdrop').length"), 1)

  app$run_js("document.getElementById('replace_dialog').click()")
  app$wait_for_js("window.lastShownDialog === 'Replacement'")

  app$click(selector = "#shiny-modal .modal-footer button")
  app$wait_for_js("!document.querySelector('#shiny-modal, .modal-backdrop')")
  expect_identical(app$get_js("document.body.style.overflow"), "")
})
