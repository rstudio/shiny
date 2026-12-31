skip_if_not_shinytest2()
library(shinytest2)

test_that("an output waiting in a hidden tab doesn't hide the page pulse", {
  app <- launch_test_app(function() {
    library(shiny)

    ui <- fluidPage(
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
  # Don't let set_inputs() wait: in test mode the server acks each input
  # message, and the ack for the hidden flag above can arrive after
  # set_inputs() starts waiting, so it would return before `n` is processed.
  app$set_inputs(n = 2, wait_ = FALSE)
  app$wait_for_js(
    "document.getElementById('txt').classList.contains('recalculating')"
  )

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
  # The server marks the output recalculating a moment before it marks the
  # page busy, so wait for both before checking the pulse.
  app$wait_for_js(
    "document.documentElement.classList.contains('shiny-busy') &&
      document.getElementById('txt').classList.contains('recalculating')"
  )
  expect_identical(
    app$get_js("getComputedStyle(document.documentElement, '::after').display"),
    "none"
  )
})

test_that("only an empty block uiOutput() trades the page pulse for a spinner", {
  app <- launch_test_app(function() {
    library(shiny)

    ui <- fluidPage(
      busyIndicatorOptions(spinner_delay = "0s"),
      actionButton("go_empty", "Render into empty output"),
      uiOutput("empty_output"),
      actionButton("go_inline", "Render into inline output"),
      p("before ", uiOutput("inline_output", inline = TRUE), " after"),
      actionButton("go_populated", "Re-render populated output"),
      uiOutput("populated_output")
    )

    server <- function(input, output, session) {
      output$empty_output <- renderUI({
        if (input$go_empty == 0) {
          return(NULL)
        }
        Sys.sleep(0.5)
        div("now populated")
      })

      output$inline_output <- renderUI({
        if (input$go_inline == 0) {
          return(NULL)
        }
        Sys.sleep(0.5)
        "inline"
      })

      output$populated_output <- renderUI({
        input$go_populated
        Sys.sleep(0.5)
        div("populated ", input$go_populated)
      })
    }

    shinyApp(ui, server)
  })

  spinner_display <- function(id) {
    app$get_js(sprintf(
      "getComputedStyle(document.getElementById('%s'), '::after').display",
      id
    ))
  }
  pulse_display <- function() {
    app$get_js("getComputedStyle(document.documentElement, '::after').display")
  }
  # Use run_js() (not click()) to trigger the click without shinytest2 itself
  # blocking until the app goes idle again -- we need to observe the
  # transient "recalculating" state in between.
  start_recalculating <- function(button, id) {
    app$run_js(sprintf("document.getElementById('%s').click()", button))
    app$wait_for_js(sprintf(
      "document.documentElement.classList.contains('shiny-busy') &&
        document.getElementById('%s').classList.contains('recalculating')",
      id
    ))
  }
  wait_for_idle <- function() {
    app$wait_for_js("!document.documentElement.classList.contains('shiny-busy')")
  }

  start_recalculating("go_empty", "empty_output")
  expect_equal(spinner_display("empty_output"), "block")
  expect_equal(pulse_display(), "none")
  wait_for_idle()
  expect_equal(app$get_text("#empty_output"), "now populated")

  # An empty inline output has no width, so a spinner would cover the
  # surrounding text.
  start_recalculating("go_inline", "inline_output")
  expect_equal(spinner_display("inline_output"), "none")
  expect_false(identical(pulse_display(), "none"))
  wait_for_idle()

  start_recalculating("go_populated", "populated_output")
  expect_equal(spinner_display("populated_output"), "none")
  expect_false(identical(pulse_display(), "none"))
})

# Other packages draw their own spinners on outputs, so the tests below mimic
# their markup: the wrappers from shinycssloaders::withSpinner() and
# shinycustomloader::withLoader(), the class shinybusy::add_loading_state() adds
# to the output, and the overlay a waiter adds inside the output.
test_that("another package's spinner on an output replaces ours", {
  app <- launch_test_app(function() {
    library(shiny)

    ui <- fluidPage(
      busyIndicatorOptions(spinner_delay = "0s"),
      actionButton("go", "Go"),
      div(class = "shiny-spinner-output-container", textOutput("cssloaders")),
      div(class = "shiny-loader-output-container", textOutput("customloader")),
      tagAppendAttributes(textOutput("shinybusy"), class = "shinybusy-block"),
      textOutput("waiter"),
      textOutput("plain")
    )
    server <- function(input, output, session) {
      for (id in c("cssloaders", "customloader", "shinybusy", "waiter", "plain")) {
        local({
          id <- id
          output[[id]] <- renderText({
            if (input$go > 0) Sys.sleep(1)
            paste(id, input$go)
          })
        })
      }
    }
    shinyApp(ui, server)
  })

  app$run_js(
    "document.getElementById('waiter').insertAdjacentHTML('beforeend', '<div class=\"waiter-overlay\"></div>')"
  )
  app$run_js("document.getElementById('go').click()")
  app$wait_for_js("document.querySelectorAll('.recalculating').length === 5")
  spinner_widths <- app$get_js(
    "Object.fromEntries(
      [...document.querySelectorAll('.recalculating')].map(
        el => [el.id, getComputedStyle(el, '::after').width]
      )
    )"
  )
  expect_equal(
    spinner_widths,
    list(cssloaders = "0px", customloader = "0px", shinybusy = "0px", waiter = "0px", plain = "32px")
  )
})

test_that("another package's spinner on a populated uiOutput() replaces the page pulse", {
  app <- launch_test_app(function() {
    library(shiny)

    ids <- c("cssloaders", "customloader", "shinybusy", "waiter")
    ui <- fluidPage(
      lapply(ids, function(id) actionButton(paste0("go_", id), id)),
      div(class = "shiny-spinner-output-container", uiOutput("cssloaders")),
      div(class = "shiny-loader-output-container", uiOutput("customloader")),
      tagAppendAttributes(uiOutput("shinybusy"), class = "shinybusy-block"),
      uiOutput("waiter")
    )
    server <- function(input, output, session) {
      for (id in ids) {
        local({
          id <- id
          output[[id]] <- renderUI({
            n <- input[[paste0("go_", id)]]
            if (n > 0) Sys.sleep(1)
            div(id, n)
          })
        })
      }
    }
    shinyApp(ui, server)
  })

  app$run_js(
    "document.getElementById('waiter').insertAdjacentHTML('beforeend', '<div class=\"waiter-overlay\"></div>')"
  )
  for (id in c("cssloaders", "customloader", "shinybusy", "waiter")) {
    app$run_js(sprintf("document.getElementById('go_%s').click()", id))
    app$wait_for_js(sprintf(
      "document.documentElement.classList.contains('shiny-busy') &&
        document.getElementById('%s').classList.contains('recalculating')",
      id
    ))
    expect_identical(
      app$get_js("getComputedStyle(document.documentElement, '::after').display"),
      "none",
      info = id
    )
    app$wait_for_idle()
  }
})

test_that("a shinycssloaders page spinner replaces the page pulse", {
  app <- launch_test_app(function() {
    library(shiny)

    ui <- fluidPage(
      actionButton("slow", "Slow"),
      div(id = "shinycssloaders-global-spinner")
    )
    server <- function(input, output, session) {
      observeEvent(input$slow, Sys.sleep(2))
    }
    shinyApp(ui, server)
  })

  app$run_js("document.getElementById('slow').click()")
  app$wait_for_js("document.documentElement.classList.contains('shiny-busy')")
  expect_identical(
    app$get_js("getComputedStyle(document.documentElement, '::after').display"),
    "none"
  )
})
