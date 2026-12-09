credsHeader <- function(user) {
  as.character(jsonlite::toJSON(list(user = user, groups = list()), auto_unbox = TRUE))
}

# A download and a data object (as server-side DT and selectize use) are the
# session-scoped routes worth protecting.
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
  session <- sessionWithRoutes("alice")
  expect_served(session)
})

test_that("sessions without a proxy-identified user serve every request", {
  session <- sessionWithRoutes()
  expect_served(session)
  expect_served(session, credsHeader("bob"))
})

test_that("an app-assigned session$user doesn't change who is served", {
  session <- sessionWithRoutes()
  session$user <- "carol"
  expect_served(session)

  session <- sessionWithRoutes("alice")
  session$user <- "carol"
  expect_served(session, credsHeader("alice"))
  expect_refused(session, credsHeader("carol"))
})

# Stands in for the request body httpuv gives to an upload POST.
fakeRookInput <- function(bytes) {
  sent <- FALSE
  list(read = function(n) {
    if (sent) return(raw(0))
    sent <<- TRUE
    bytes
  })
}

uploadRequest <- function(session, uploadUrl, credentials = NULL) {
  bytes <- charToRaw("upload")
  req <- list(
    PATH_INFO = sub(paste0("^session/", session$token), "", sub("\\?.*$", "", uploadUrl)),
    REQUEST_METHOD = "POST",
    HTTP_SHINY_FILE_NAME = "a.txt",
    HTTP_SHINY_FILE_TYPE = "text/plain",
    CONTENT_LENGTH = length(bytes),
    rook.input = fakeRookInput(bytes)
  )
  req$HTTP_SHINY_SERVER_CREDENTIALS <- credentials
  session$handleRequest(req)
}

test_that("file uploads are refused for a different proxy-identified user", {
  session <- sessionWithRoutes("alice")
  upload <- session$`@uploadInit`(list(list(name = "a.txt", size = 6, type = "text/plain")))

  expect_null(uploadRequest(session, upload$uploadUrl, credsHeader("bob")))

  response <- uploadRequest(session, upload$uploadUrl, credsHeader("alice"))
  expect_equal(response$status, 200)
})

test_that("a refused request looks like an unknown session token to the router", {
  session <- sessionWithRoutes("alice")
  appsByToken$set(session$token, session)
  withr::defer(appsByToken$remove(session$token))

  routerRequest <- function(token, credentials) {
    sessionHandler(list(
      PATH_INFO = paste0("/session/", token, "/download/dl"),
      SCRIPT_NAME = "",
      HTTP_SHINY_SERVER_CREDENTIALS = credentials
    ))
  }

  expect_equal(routerRequest(session$token, credsHeader("alice"))$status, 200)
  expect_null(routerRequest(session$token, credsHeader("bob")))
  expect_null(routerRequest("0123456789abcdef", credsHeader("bob")))
})

test_that("websocket credentials set session$user and session$groups", {
  creds <- '{"user":"alice","groups":["admins","staff"]}'
  session <- ShinySession$new(list(
    request = list(HTTP_SHINY_SERVER_CREDENTIALS = creds),
    send = function(...) NULL
  ))
  expect_identical(session$user, "alice")
  expect_identical(session$groups, c("admins", "staff"))
})

test_that("malformed websocket credentials leave the session without a user", {
  for (creds in c("not json", "[1,2,3]")) {
    session <- ShinySession$new(list(
      request = list(HTTP_SHINY_SERVER_CREDENTIALS = creds),
      send = function(...) NULL
    ))
    expect_null(session$user)
    expect_null(session$groups)
  }
})
