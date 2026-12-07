test_that("serviceApp() waits in milliseconds while a later op is pending", {
  timeouts <- numeric()
  local_mocked_bindings(service = function(timeoutMs) {
    timeouts <<- c(timeouts, timeoutMs)
    invisible()
  })
  cancel <- later::later(function() NULL, 5)
  withr::defer(cancel())

  serviceApp()

  # The next later op is ~5 s away, so the wait is capped by `maxTimeout`
  # (100 ms interactive, 1000 ms otherwise), not ~5 ms.
  expect_length(timeouts, 1)
  expect_gte(timeouts[[1]], 100)
})
