credsHeader <- function(user) {
  as.character(jsonlite::toJSON(list(user = user, groups = list()), auto_unbox = TRUE))
}

# A ShinySession whose websocket arrived through a hosting proxy (e.g. Posit
# Connect) that identified the user as `proxyUser`, with one file registered
# at the session-scoped `/file/f` route.
sessionWithFile <- function(proxyUser = NULL) {
  request <- list()
  if (!is.null(proxyUser)) {
    request$HTTP_SHINY_SERVER_CREDENTIALS <- credsHeader(proxyUser)
  }
  session <- ShinySession$new(list(request = request, send = function(...) NULL))
  session$files$set("f", list(contentType = "text/plain", data = "secret"))
  session
}

fileRequest <- function(session, credentials = NULL) {
  req <- list(PATH_INFO = "/file/f")
  req$HTTP_SHINY_SERVER_CREDENTIALS <- credentials
  session$handleRequest(req)
}

expect_served <- function(response) {
  expect_false(is.null(response))
  expect_equal(response$status, 200L)
}

test_that("session routes are served to the user who owns the session", {
  session <- sessionWithFile("alice")
  expect_identical(session$user, "alice")
  expect_served(fileRequest(session, credsHeader("alice")))
})

test_that("session routes refuse a different proxy-identified user", {
  session <- sessionWithFile("alice")
  expect_null(fileRequest(session, credsHeader("bob")))
})

test_that("session routes refuse malformed or user-less credentials", {
  session <- sessionWithFile("alice")
  expect_null(fileRequest(session, "not json"))
  expect_null(fileRequest(session, "[1,2,3]"))
  expect_null(fileRequest(session, '{"groups":["g"]}'))
})

test_that("session routes are served when the request carries no credentials", {
  # Shiny Server Pro sends credentials with the websocket but not with HTTP
  # requests, so a missing header can't be treated as a different user.
  session <- sessionWithFile("alice")
  expect_served(fileRequest(session))
})

test_that("sessions without a proxy-identified user serve every request", {
  session <- sessionWithFile()
  expect_served(fileRequest(session))
  expect_served(fileRequest(session, credsHeader("bob")))
})

test_that("an app-assigned session$user doesn't change who is served", {
  # Apps with their own login flow assign session$user directly; only the
  # identity supplied by the hosting proxy decides who may use session routes.
  session <- sessionWithFile()
  session$user <- "carol"
  expect_served(fileRequest(session))

  session <- sessionWithFile("alice")
  session$user <- "carol"
  expect_served(fileRequest(session, credsHeader("alice")))
  expect_null(fileRequest(session, credsHeader("carol")))
})
