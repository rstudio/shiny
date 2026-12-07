test_that("serviceApp() converts later::next_op_secs() to milliseconds", {
  timeouts <- numeric()
  local_mocked_bindings(service = function(timeoutMs) {
    timeouts <<- c(timeouts, timeoutMs)
    invisible()
  })
  # Earlier tests can leave overdue Shiny timers and `later` ops behind, which
  # would make serviceApp() (correctly) ask for the 1 ms minimum. Pin both.
  local_mocked_bindings(timerCallbacks = TimerCallbacks$new())
  local_mocked_bindings(next_op_secs = function(...) 0.05, .package = "later")

  serviceApp()

  expect_equal(timeouts, 50)
})
