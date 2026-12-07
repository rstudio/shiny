credsHeader <- function(user) {
  as.character(jsonlite::toJSON(list(user = user, groups = list()), auto_unbox = TRUE))
}

# A ShinySession whose websocket arrived through a hosting proxy (e.g. Posit
# Connect) that identified the user as `proxyUser`. It has a download (as
# downloadHandler() registers) and a data object (as server-side DT and
# selectize register), both served from session-scoped URLs.
sessionWithRoutes <- function(proxyUser = NULL) {
  request <- list()
  if (!is.null(proxyUser)) {
    request$HTTP_SHINY_SERVER_CREDENTIALS <- credsHeader(proxyUser)
  }
  session <- ShinySession$new(list(request = request, send = function(...) NULL))
  session$registerDownload("dl", "data.txt", "text/plain", function(file) {
    writeLines("secret", file)
  })
  session$registerDataObj("tbl", "secret", function(data, req) {
    httpResponse(200, "text/plain", data)
  })
  session
}

sessionRequest <- function(session, path, credentials = NULL) {
  req <- list(PATH_INFO = path)
  req$HTTP_SHINY_SERVER_CREDENTIALS <- credentials
  session$handleRequest(req)
}

expect_served <- function(session, credentials = NULL) {
  for (path in c("/download/dl", "/dataobj/tbl")) {
    response <- sessionRequest(session, path, credentials)
    expect_false(is.null(response), label = path)
    expect_equal(response$status, 200, label = path)
  }
}

expect_refused <- function(session, credentials = NULL) {
  for (path in c("/download/dl", "/dataobj/tbl")) {
    expect_null(sessionRequest(session, path, credentials), label = path)
  }
}

test_that("session routes are served to the user who owns the session", {
  session <- sessionWithRoutes("alice")
  expect_identical(session$user, "alice")
  expect_served(session, credsHeader("alice"))
})

test_that("session routes refuse a different proxy-identified user", {
  session <- sessionWithRoutes("alice")
  expect_refused(session, credsHeader("bob"))
})

test_that("session routes refuse malformed or user-less credentials", {
  session <- sessionWithRoutes("alice")
  expect_refused(session, "not json")
  expect_refused(session, "[1,2,3]")
  expect_refused(session, '{"groups":["g"]}')
})

test_that("session routes are served when the request carries no credentials", {
  # Shiny Server Pro sends credentials with the websocket but not with HTTP
  # requests, so a missing header can't be treated as a different user.
  session <- sessionWithRoutes("alice")
  expect_served(session)
})

test_that("sessions without a proxy-identified user serve every request", {
  session <- sessionWithRoutes()
  expect_served(session)
  expect_served(session, credsHeader("bob"))
})

test_that("an app-assigned session$user doesn't change who is served", {
  # Apps with their own login flow assign session$user directly; only the
  # identity supplied by the hosting proxy decides who may use session routes.
  session <- sessionWithRoutes()
  session$user <- "carol"
  expect_served(session)

  session <- sessionWithRoutes("alice")
  session$user <- "carol"
  expect_served(session, credsHeader("alice"))
  expect_refused(session, credsHeader("carol"))
})
