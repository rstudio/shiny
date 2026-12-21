skip_if_not_shinytest2()

test_that("switching themes keeps app overrides after Bootstrap", {
  app <- launch_test_app(function() {
    library(shiny)
    light <- bslib::bs_theme(version = 5)
    dark <- bslib::bs_theme(version = 5, bg = "black", fg = "white")
    shinyApp(
      bslib::page_fillable(
        theme = light,
        tags$head(
          tags$style(id = "custom-padding", ".btn { --bs-btn-padding-x: 37px; }"),
          # An app can disable transitions and still switch themes.
          tags$style("div { transition: none !important; }")
        ),
        checkboxInput("dark", "Dark mode"),
        actionButton("sizing", "Button with custom padding"),
        actionButton("rapid", "Switch themes twice")
      ),
      function(input, output, session) {
        observeEvent(input$dark, {
          session$setCurrentTheme(if (isTRUE(input$dark)) dark else light)
        }, ignoreInit = TRUE)
        observeEvent(input$rapid, {
          session$setCurrentTheme(dark)
          session$setCurrentTheme(light)
        })
      }
    )
  })

  padding <- function() app$get_js("getComputedStyle(document.getElementById('sizing')).paddingLeft")
  bootstrap_count <- "document.querySelectorAll('head link[href^=bootstrap-]').length"
  bootstrap_before_override <- "Boolean(document.getElementById('custom-padding').compareDocumentPosition(document.querySelector('head link[href^=bootstrap-]')) & Node.DOCUMENT_POSITION_PRECEDING)"

  expect_identical(padding(), "37px")
  for (dark in c(TRUE, FALSE)) {
    bg <- if (dark) "rgb(0, 0, 0)" else "rgb(255, 255, 255)"
    app$set_inputs(dark = dark)
    app$wait_for_js(sprintf('getComputedStyle(document.body).backgroundColor === "%s"', bg))
    app$wait_for_js(paste(bootstrap_count, "=== 1"))
    expect_true(app$get_js(bootstrap_before_override))
    expect_identical(padding(), "37px")
  }

  app$run_js("new MutationObserver(changes => {
    for (const change of changes) {
      for (const node of change.addedNodes) {
        if (node instanceof HTMLLinkElement && node.getAttribute('href').startsWith('bootstrap-')) {
          window.bootstrapRestyles = (window.bootstrapRestyles || 0) + 1;
        }
      }
    }
  }).observe(document.head, { childList: true });")
  app$click("rapid")
  app$wait_for_js("window.bootstrapRestyles === 2")
  app$wait_for_js(paste(bootstrap_count, "=== 1"))
  expect_true(app$get_js(bootstrap_before_override))
  expect_identical(padding(), "37px")
  expect_identical(app$get_js("getComputedStyle(document.body).backgroundColor"), "rgb(255, 255, 255)")
})
