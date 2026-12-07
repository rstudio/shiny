skip_if_not_shinytest2()
library(shinytest2)

test_that("the client error console stays above a fixed header", {
  app <- launch_test_app(function() {
    library(shiny)
    options(shiny.client_devmode = TRUE)

    ui <- fluidPage(
      tags$header(
        style = "position: fixed; inset: 0 0 auto; height: 50px; z-index: 1030;",
        "Dashboard header"
      )
    )
    shinyApp(ui, function(input, output, session) {})
  })

  app$run_js("window.dispatchEvent(new CustomEvent('shiny:client-message', {
    detail: { message: 'Example client error', status: 'error' }
  }))")
  app$wait_for_js("(() => {
    const console = document.querySelector('shiny-error-console');
    return console && console.shadowRoot?.querySelector('button.close-button') &&
      console.getAnimations().length === 0;
  })()")

  expect_true(app$get_js("(() => {
    const console = document.querySelector('shiny-error-console');
    const closeButton = console.shadowRoot.querySelector('button.close-button');
    const bounds = closeButton.getBoundingClientRect();
    const x = bounds.x + bounds.width / 2;
    const y = bounds.y + bounds.height / 2;
    return document.elementFromPoint(x, y) === console;
  })()"))
})
