skip_if_not_shinytest2()
library(shinytest2)

test_that("an error rendering one output leaves other outputs operational", {
  app <- launch_test_app(function() {
    library(shiny)

    ui <- fluidPage(
      textOutput("broken"),
      textOutput("other")
    )
    server <- function(input, output, session) {
      output$broken <- renderText("0")
      output$other <- renderText("Value 0")
    }
    shinyApp(ui, server)
  })

  app$run_js("(() => {
    window.renderErrors = [];
    const reportError = console.error.bind(console);
    console.error = (...args) => {
      if (typeof args[0] === 'string') window.renderErrors.push(args[0]);
      reportError(...args);
    };
    const binding = $('#broken').data('shiny-output-binding');
    const render = binding.onValueChange.bind(binding);
    binding.onValueChange = (value) => {
      if (value === '1') throw new Error('Test output rendering error');
      return render(value);
    };
    window.sendTestValues = (value) => {
      const client = Shiny.shinyapp;
      client.taskQueue.enqueue(() => client.dispatchMessage(JSON.stringify({
        values: { broken: value, other: 'Value ' + value },
      })));
    };
  })()")

  app$run_js("window.sendTestValues('1')")
  app$wait_for_js("window.renderErrors.some(x => x.endsWith('Test output rendering error'))")
  expect_equal(app$get_js("document.getElementById('other').textContent"), "Value 1")

  app$run_js("window.sendTestValues('2')")
  app$wait_for_js("document.getElementById('other').textContent === 'Value 2'")
  expect_equal(app$get_js("document.getElementById('broken').textContent"), "2")
})
