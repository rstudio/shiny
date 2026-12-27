test_that("ExtendedTask serializes calls made by a completion observer", {
  resolvers <- list()
  task <- ExtendedTask$new(function(id) {
    promises::promise(function(resolve, reject) {
      resolvers[[id]] <<- resolve
    })
  })
  observer <- observe({
    if (task$status() == "success" && task$result() == 1) {
      task$invoke(2)
      task$invoke(3)
    }
  })
  withr::defer(observer$destroy())

  # Flush observers between callbacks, as the app's event loop does.
  drain <- function() {
    while (later::run_now(all = FALSE)) {
      flushReact()
    }
  }
  task$invoke(1)
  flushReact()
  resolvers[[1]](1)
  drain()
  expect_length(resolvers, 2)
  resolvers[[2]](2)
  drain()
  expect_length(resolvers, 3)
  resolvers[[3]](3)
  drain()
  expect_equal(isolate(task$result()), 3)
})
