skip_if_not_shinytest2()
library(shinytest2)

test_that("keyboard selection in a multiselect announces the selected choice", {
  app <- launch_test_app(function() {
    library(shiny)
    ui <- fluidPage(selectInput(
      "states",
      "States",
      choices = c(Iowa = "IA", Alabama = "AL", Alaska = "AK"),
      selected = "IA",
      multiple = TRUE
    ))
    shinyApp(ui, function(input, output, session) {})
  })

  app$run_js("document.querySelector('#states + .selectize-control input').focus()")
  app$wait_for_js("
    document.querySelector('#states + .selectize-control .option.active')
      ?.dataset.value === 'AL'
  ")
  keyboard <- app$get_chromote_session()$Input
  keyboard$dispatchKeyEvent(
    type = "keyDown",
    key = "Enter",
    code = "Enter",
    windowsVirtualKeyCode = 13L
  )
  keyboard$dispatchKeyEvent(
    type = "keyUp",
    key = "Enter",
    code = "Enter",
    windowsVirtualKeyCode = 13L
  )

  expect_identical(
    unlist(app$get_value(input = "states"), use.names = FALSE),
    c("IA", "AL")
  )
  expect_identical(app$get_js("
    document.querySelector('[role=status][aria-live=polite]')?.textContent ?? ''
  "), "Selected Alabama")
})
