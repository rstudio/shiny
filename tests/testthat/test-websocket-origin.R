# Keep the IDE running the tests from supplying its own origin or advice.
withr::local_envvar(
  RSTUDIO_PROGRAM_MODE = NA,
  RS_SERVER_URL = NA,
  POSITRON_MODE = NA,
  SHINY_WEBSOCKET_ALLOWED_ORIGINS = NA,
  .local_envir = teardown_env()
)

# Cross-origin handshakes are logged once per origin per process; start each
# test that checks the log from a clean slate.
local_origin_log <- function(env = parent.frame()) {
  .globals$wsOriginsLogged <- NULL
  withr::defer(.globals$wsOriginsLogged <- NULL, envir = env)
}

test_that("handshakes without an Origin header are allowed", {
  # Non-browser clients (hosting platforms, load-testing tools) don't send Origin
  expect_true(wsHandshakeOriginAllowed(list(HTTP_HOST = "localhost:8000")))
})

test_that("same-origin handshakes are allowed", {
  expect_true(wsHandshakeOriginAllowed(list(
    HTTP_HOST = "localhost:8000",
    HTTP_ORIGIN = "http://localhost:8000"
  )))
  expect_true(wsHandshakeOriginAllowed(list(
    HTTP_HOST = "example.com",
    HTTP_ORIGIN = "https://example.com"
  )))
})

test_that("cross-origin handshakes are rejected", {
  expect_false(wsHandshakeOriginAllowed(list(
    HTTP_HOST = "localhost:8000",
    HTTP_ORIGIN = "http://evil.example.com"
  )))
  # Sibling subdomains don't match
  expect_false(wsHandshakeOriginAllowed(list(
    HTTP_HOST = "app.example.com",
    HTTP_ORIGIN = "https://attacker.example.com"
  )))
  # Cookies are port-agnostic, so same-hostname/different-port must not match
  expect_false(wsHandshakeOriginAllowed(list(
    HTTP_HOST = "example.com:8000",
    HTTP_ORIGIN = "http://example.com:9999"
  )))
})

test_that("hostname comparison is case-insensitive", {
  expect_true(wsHandshakeOriginAllowed(list(
    HTTP_HOST = "Example.COM:8000",
    HTTP_ORIGIN = "http://example.com:8000"
  )))
})

test_that("opaque and unparseable origins are rejected", {
  expect_false(wsHandshakeOriginAllowed(list(
    HTTP_HOST = "localhost:8000",
    HTTP_ORIGIN = "null"
  )))
  expect_false(wsHandshakeOriginAllowed(list(
    HTTP_HOST = "localhost:8000",
    HTTP_ORIGIN = "http://"
  )))
})

test_that("scheme-less origins are rejected when the request scheme is known", {
  expect_false(wsHandshakeOriginAllowed(list(
    HTTP_HOST = "localhost:8000",
    HTTP_X_FORWARDED_PROTO = "http",
    HTTP_ORIGIN = "localhost:8000"
  )))
})

test_that("X-Forwarded-Host is accepted as a candidate", {
  expect_true(wsHandshakeOriginAllowed(list(
    HTTP_HOST = "127.0.0.1:8000",
    HTTP_X_FORWARDED_HOST = "example.com",
    HTTP_ORIGIN = "https://example.com"
  )))
})

test_that("only the first entry of an X-Forwarded-Host chain is trusted", {
  # The leftmost entry is the client-facing host; later entries are
  # internal proxy hops that no legitimate origin should match.
  expect_true(wsHandshakeOriginAllowed(list(
    HTTP_HOST = "127.0.0.1:8000",
    HTTP_X_FORWARDED_HOST = "example.com, cdn-internal.example.net",
    HTTP_ORIGIN = "https://example.com"
  )))
  expect_false(wsHandshakeOriginAllowed(list(
    HTTP_HOST = "127.0.0.1:8000",
    HTTP_X_FORWARDED_HOST = "internal.example.com, example.com",
    HTTP_ORIGIN = "https://example.com"
  )))
})

test_that("extra origins can be allowed via env var", {
  req <- list(
    HTTP_HOST = "localhost:8000",
    HTTP_ORIGIN = "https://embed.example.com"
  )

  withr::local_envvar(
    SHINY_WEBSOCKET_ALLOWED_ORIGINS = "https://embed.example.com, other.example.org:9000"
  )
  expect_true(wsHandshakeOriginAllowed(req))
  expect_true(wsHandshakeOriginAllowed(list(
    HTTP_HOST = "localhost:8000",
    HTTP_ORIGIN = "http://other.example.org:9000"
  )))
  expect_false(wsHandshakeOriginAllowed(list(
    HTTP_HOST = "localhost:8000",
    HTTP_ORIGIN = "https://evil.example.com"
  )))
})

test_that("enforcement mode resolves from env var", {
  # Default is enforce
  withr::local_envvar(SHINY_WEBSOCKET_CHECK_ORIGIN = NA)
  expect_identical(wsCheckOriginMode(), "enforce")

  # The three canonical string values, case-insensitive
  for (value in c("enforce", "ENFORCE", "Enforce")) {
    withr::local_envvar(SHINY_WEBSOCKET_CHECK_ORIGIN = value)
    expect_identical(wsCheckOriginMode(), "enforce")
  }
  for (value in c("warn", "WARN")) {
    withr::local_envvar(SHINY_WEBSOCKET_CHECK_ORIGIN = value)
    expect_identical(wsCheckOriginMode(), "warn")
  }
  for (value in c("off", "OFF")) {
    withr::local_envvar(SHINY_WEBSOCKET_CHECK_ORIGIN = value)
    expect_identical(wsCheckOriginMode(), "off")
  }

  # Unrecognized values fall back to the default
  for (value in c("true", "false", "1", "0", "yes", "no", "bogus", "")) {
    withr::local_envvar(SHINY_WEBSOCKET_CHECK_ORIGIN = value)
    expect_identical(wsCheckOriginMode(), "enforce")
  }
})

test_that("cross-origin log explains the refusal and how to allow the origin", {
  req <- list(
    HTTP_HOST = "localhost:8000",
    HTTP_ORIGIN = "http://evil.example.com"
  )
  for (action in c("warn", "reject")) {
    local_origin_log()
    msg <- testthat::capture_messages(logCrossOriginOnce(req, action))
    expect_length(msg, 1)
    expect_match(msg, "from a page at http://evil.example.com", fixed = TRUE)
    expect_match(msg, "send the original host in the X-Forwarded-Host header")
    expect_match(
      msg,
      "add http://evil.example.com to the SHINY_WEBSOCKET_ALLOWED_ORIGINS",
      fixed = TRUE
    )
    # Turning the check off is documented, but not something to suggest
    expect_no_match(msg, "CHECK_ORIGIN=off")
    # Second call with the same origin is silent
    expect_silent(logCrossOriginOnce(req, action))
  }
})

test_that("origins that can't be allowed get no fix", {
  for (origin in c("null", "file://", "http://")) {
    local_origin_log()
    msg <- testthat::capture_messages(logCrossOriginOnce(
      list(HTTP_HOST = "localhost:8000", HTTP_ORIGIN = origin),
      "reject"
    ))
    expect_length(msg, 1)
    expect_no_match(msg, "SHINY_WEBSOCKET_ALLOWED_ORIGINS", fixed = TRUE)
    expect_no_match(msg, "own app", fixed = TRUE)
    expect_no_match(msg, "\n\n\n", fixed = TRUE)
  }
})

test_that("cross-origin log names the X-Forwarded-Host it was checked against", {
  # Behind a reverse proxy, Host alone can't tell an admin whether the proxy
  # forwarded the public host, which is the usual cause of false rejections
  local_origin_log()
  expect_message(
    logCrossOriginOnce(
      list(
        HTTP_HOST = "localhost:8000",
        HTTP_X_FORWARDED_HOST = "app.example.com",
        HTTP_ORIGIN = "https://evil.example.com"
      ),
      "reject"
    ),
    "app.example.com",
    fixed = TRUE
  )
  expect_message(
    logCrossOriginOnce(
      list(
        HTTP_HOST = "localhost:8000",
        HTTP_ORIGIN = "https://other.example.com"
      ),
      "reject"
    ),
    "no X-Forwarded-Host",
    fixed = TRUE
  )
})

test_that("cross-origin log leads with updating Positron in a browser", {
  # Positron's preview proxy rewrites Host and, before 2026.12.0, did not set
  # X-Forwarded-Host, so its own app previews were rejected
  req <- list(
    HTTP_HOST = "127.0.0.1:49175",
    HTTP_ORIGIN = "http://127.0.0.1:8080"
  )
  for (action in c("warn", "reject")) {
    withr::local_envvar(
      POSITRON_MODE = "server",
      POSITRON_VERSION = "2026.11.2"
    )
    local_origin_log()
    msg <- testthat::capture_messages(logCrossOriginOnce(req, action))
    expect_match(msg, "Positron 2026.11.2", fixed = TRUE)
    expect_match(msg, "update Positron to 2026.12.0 or later", fixed = TRUE)
    expect_match(
      msg,
      "if http://127.0.0.1:8080 is your Positron address",
      fixed = TRUE
    )
    expect_lt(
      regexpr("update Positron", msg, fixed = TRUE),
      regexpr("SHINY_WEBSOCKET_ALLOWED_ORIGINS", msg, fixed = TRUE)
    )
  }

  no_hint <- function(mode, version) {
    withr::local_envvar(POSITRON_MODE = mode, POSITRON_VERSION = version)
    local_origin_log()
    msg <- testthat::capture_messages(logCrossOriginOnce(req, "reject"))
    expect_length(msg, 1)
    expect_no_match(msg, "Positron")
  }
  no_hint("server", "2026.12.0")
  no_hint("server", "2027.01.0")
  no_hint("desktop", "2026.11.2")
  no_hint(NA, NA)
  no_hint("server", NA)
  no_hint("server", "not-a-version")
})

test_that("cross-origin logging is bounded, since the client picks the origin", {
  local_origin_log()
  hostile <- function(i) {
    list(
      HTTP_HOST = "localhost:8000",
      HTTP_ORIGIN = sprintf("http://evil%d.example.com", i)
    )
  }

  for (i in seq_len(100)) {
    expect_message(
      logCrossOriginOnce(hostile(i), "reject"),
      sprintf("evil%d\\.", i)
    )
  }
  expect_message(logCrossOriginOnce(hostile(101), "reject"), "suppressed")
  expect_silent(logCrossOriginOnce(hostile(102), "reject"))
  expect_lte(length(.globals$wsOriginsLogged), 101)
})

test_that("RS_SERVER_URL covers the RStudio Server proxy", {
  req <- list(
    HTTP_HOST = "localhost:8787",
    HTTP_ORIGIN = "https://workbench.example.com"
  )

  withr::local_envvar(RS_SERVER_URL = NA)
  expect_false(wsHandshakeOriginAllowed(req))

  withr::local_envvar(RS_SERVER_URL = "https://workbench.example.com/")
  expect_true(wsHandshakeOriginAllowed(req))

  # Server URL with a sub-path prefix (e.g. www-root-path)
  withr::local_envvar(RS_SERVER_URL = "https://workbench.example.com/rstudio/")
  expect_true(wsHandshakeOriginAllowed(req))

  # Unrelated origins are still rejected
  expect_false(wsHandshakeOriginAllowed(list(
    HTTP_HOST = "localhost:8787",
    HTTP_ORIGIN = "http://evil.example.com"
  )))
})

local_rstudio_server_app <- function(env = parent.frame()) {
  withr::local_envvar(RSTUDIO_PROGRAM_MODE = "server", .local_envir = env)
  app <- shinyApp(fluidPage(), function(input, output) {})
  handle <- startApp(app, launch.browser = FALSE, quiet = TRUE)
  withr::defer(handle$stop(), envir = env)
  handle
}

test_that("RStudio Server can recover the app's origin after Restart R", {
  handle <- local_rstudio_server_app()
  withr::local_envvar(RS_SERVER_URL = "")
  withr::local_environment(list(
    .rs.api.translateLocalUrl = function(url, absolute = FALSE) {
      if (!identical(url, handle$url())) return(url)
      path <- "s/example/p/12345678/"
      if (absolute) paste0("https://workbench.example.com:8443/", path) else path
    }
  ), name = "tools:rstudio")
  req <- list(
    HTTP_HOST = "localhost:4567",
    HTTP_ORIGIN = "https://workbench.example.com:8443"
  )
  expect_true(wsHandshakeOriginAllowed(req))
  for (origin in c(
    "http://workbench.example.com:8443",
    "https://workbench.example.com",
    "https://other.example.com"
  )) {
    other <- list(HTTP_HOST = req$HTTP_HOST, HTTP_ORIGIN = origin)
    expect_false(wsHandshakeOriginAllowed(other))
    expect_no_match(crossOriginMessage(other, "reject"), "Refresh")
  }

  withr::local_envvar(RS_SERVER_URL = "https://current.example.com/")
  expect_false(wsHandshakeOriginAllowed(req))
  withr::local_envvar(RS_SERVER_URL = NA, RSTUDIO_PROGRAM_MODE = "desktop")
  expect_false(wsHandshakeOriginAllowed(req))

  withr::local_envvar(RSTUDIO_PROGRAM_MODE = "server")
  handle$stop()
  expect_false(wsHandshakeOriginAllowed(req))
})

test_that("only RStudio in server mode gets advice to refresh the IDE", {
  local_rstudio_server_app()
  withr::local_environment(list(), name = "tools:rstudio")
  req <- list(
    HTTP_HOST = "localhost:4567",
    HTTP_ORIGIN = "https://workbench.example.com"
  )
  expect_false(wsHandshakeOriginAllowed(req))
  for (action in c("warn", "reject")) {
    msg <- crossOriginMessage(req, action)
    expect_match(msg, "RStudio Server")
    expect_match(msg, "RStudio on Posit Workbench")
    expect_match(msg, "Refresh your RStudio browser tab")
    expect_match(msg, "new Terminal")
    expect_lt(
      regexpr("Refresh", msg),
      regexpr("SHINY_WEBSOCKET_ALLOWED_ORIGINS", msg)
    )
    expect_match(msg, "Request headers")
  }
  for (mode in c("desktop", NA)) {
    withr::local_envvar(RSTUDIO_PROGRAM_MODE = mode)
    expect_no_match(crossOriginMessage(req, "reject"), "Refresh")
  }
})

test_that("failed or untranslated IDE URLs never authorize an origin", {
  handle <- local_rstudio_server_app()
  withr::local_environment(list(
    .rs.api.translateLocalUrl = function(url, absolute) result(url)
  ), name = "tools:rstudio")
  req <- list(HTTP_HOST = "localhost:4567", HTTP_ORIGIN = "https://p")
  result <- function(url) "p/12345678/"
  expect_false(wsHandshakeOriginAllowed(req))
  result <- function(url) stop("IDE unavailable")
  expect_false(wsHandshakeOriginAllowed(req))
  result <- identity
  req$HTTP_ORIGIN <- handle$url()
  expect_false(wsHandshakeOriginAllowed(req))
})

test_that("Posit Connect's SockJS proxy is allowed, its direct path is not", {
  # Connect rewrites Host to the app's local port and sends no
  # X-Forwarded-Host. Browser sessions arrive through its SockJS proxy, which
  # dials the app without an Origin header.
  connect <- list(
    HTTP_HOST = "127.0.0.1:41191",
    HTTP_X_FORWARDED_PROTO = "https"
  )
  expect_true(wsHandshakeOriginAllowed(connect))

  # A WebSocket opened straight to /content/<id>/websocket/ keeps the
  # browser's Origin
  expect_false(wsHandshakeOriginAllowed(c(
    connect,
    list(HTTP_ORIGIN = "https://evil.example.com")
  )))
})

test_that("Posit Connect Cloud's SockJS proxy is allowed", {
  # Headers seen by a shiny 1.16.0 app deployed to Connect Cloud (2026-12):
  # Host is the app's local port, X-Forwarded-Host is the public share host,
  # and the SockJS proxy sends no Origin.
  connectCloud <- list(
    HTTP_HOST = "127.0.0.1:40863",
    HTTP_X_FORWARDED_HOST = "01a275fd.share.connect.posit.cloud"
  )
  expect_true(wsHandshakeOriginAllowed(connectCloud))

  # Other sites are still rejected
  expect_false(wsHandshakeOriginAllowed(c(
    connectCloud,
    list(HTTP_ORIGIN = "https://evil.example.com")
  )))
})

test_that("isWebSocketUpgrade detects upgrade requests", {
  expect_true(isWebSocketUpgrade(list(HTTP_UPGRADE = "websocket")))
  expect_true(isWebSocketUpgrade(list(HTTP_UPGRADE = "WebSocket")))
  expect_false(isWebSocketUpgrade(list()))
  expect_false(isWebSocketUpgrade(list(HTTP_UPGRADE = "h2c")))
})

test_that("onHeaders enforces cross-origin WebSocket upgrades per mode", {
  withr::defer(handlerManager$clear())

  onHeaders <- handlerManager$createHttpuvApp()$onHeaders

  wsUpgrade <- function(headers) {
    c(list(HTTP_UPGRADE = "websocket"), headers)
  }

  hostile <- wsUpgrade(list(
    HTTP_HOST = "localhost:8000",
    HTTP_ORIGIN = "http://evil.example.com"
  ))

  # Enforce mode (the default): rejected with 403 before the handshake
  # completes
  local_origin_log()
  withr::local_envvar(SHINY_WEBSOCKET_CHECK_ORIGIN = NA)
  expect_message(resp <- onHeaders(hostile), "Shiny refused a connection")
  expect_identical(resp$status, 403L)
  # Browsers never show this body, so it only points to the log
  expect_match(resp$body, "See the app's log for details.", fixed = TRUE)

  # Warn mode: allowed to proceed, with a message that names the mode
  local_origin_log()
  withr::local_envvar(SHINY_WEBSOCKET_CHECK_ORIGIN = "warn")
  expect_message(
    expect_null(onHeaders(hostile)),
    "http://evil.example.com.*SHINY_WEBSOCKET_CHECK_ORIGIN=warn"
  )

  # Off mode: allowed silently
  withr::local_envvar(SHINY_WEBSOCKET_CHECK_ORIGIN = "off")
  expect_silent(expect_null(onHeaders(hostile)))

  withr::local_envvar(SHINY_WEBSOCKET_CHECK_ORIGIN = "enforce")

  # Same-origin upgrade: allowed to proceed (NULL means continue processing)
  expect_null(onHeaders(wsUpgrade(list(
    HTTP_HOST = "localhost:8000",
    HTTP_ORIGIN = "http://localhost:8000"
  ))))

  # Upgrade without an Origin header: allowed (non-browser client)
  expect_null(onHeaders(wsUpgrade(list(HTTP_HOST = "localhost:8000"))))

  # Ordinary HTTP requests are unaffected, even with a foreign Origin
  expect_null(onHeaders(list(
    HTTP_HOST = "localhost:8000",
    HTTP_ORIGIN = "http://evil.example.com"
  )))
})

test_that("httpuv rejects a cross-origin upgrade in enforce mode", {
  # Goes through a real httpuv server, so a future httpuv change that skips
  # onHeaders on upgrade requests fails here.
  withr::defer(handlerManager$clear())
  local_origin_log()
  withr::local_envvar(SHINY_WEBSOCKET_CHECK_ORIGIN = "enforce")
  opened <- 0
  handlerManager$addWSHandler(
    function(ws) {
      opened <<- opened + 1
      TRUE
    },
    "test"
  )
  port <- httpuv::randomPort()
  server <- httpuv::startServer(
    "127.0.0.1",
    port,
    handlerManager$createHttpuvApp()
  )
  withr::defer(httpuv::stopServer(server))

  # Returns the status line of the server's reply to a WebSocket upgrade.
  # Non-blocking, with httpuv::service() in the loop, because httpuv runs
  # onHeaders on this (main) R thread.
  handshakeStatus <- function(origin) {
    con <- socketConnection("127.0.0.1", port, blocking = FALSE, open = "r+b")
    on.exit(close(con))
    writeLines(
      c(
        "GET /websocket/ HTTP/1.1",
        paste0("Host: 127.0.0.1:", port),
        "Upgrade: websocket",
        "Connection: Upgrade",
        "Sec-WebSocket-Key: dGhlIHNhbXBsZSBub25jZQ==",
        "Sec-WebSocket-Version: 13",
        paste0("Origin: ", origin),
        ""
      ),
      con,
      sep = "\r\n"
    )
    status <- NA_character_
    for (i in seq_len(100)) {
      httpuv::service(50)
      line <- readLines(con, n = 1, warn = FALSE)
      if (length(line) > 0) {
        status <- line
        break
      }
    }
    # As of httpuv 1.6.17 the upgrade still completes after the 403, so keep
    # servicing long enough for onWSOpen to run
    for (i in seq_len(5)) {
      httpuv::service(50)
    }
    status
  }

  expect_message(
    status <- handshakeStatus("http://evil.example.com"),
    "Shiny refused a connection"
  )
  expect_match(status, "^HTTP/1.1 403")
  expect_identical(opened, 0)

  status <- handshakeStatus(paste0("http://127.0.0.1:", port))
  expect_match(status, "^HTTP/1.1 101")
  expect_identical(opened, 1)
})

test_that("an error in the origin check fails open in warn and closed in enforce", {
  withr::defer(handlerManager$clear())
  onHeaders <- handlerManager$createHttpuvApp()$onHeaders
  local_mocked_bindings(
    wsHandshakeOriginAllowed = function(req) stop("boom")
  )
  req <- list(
    HTTP_UPGRADE = "websocket",
    HTTP_HOST = "localhost:8000",
    HTTP_ORIGIN = "http://localhost:8000"
  )

  withr::local_envvar(SHINY_WEBSOCKET_CHECK_ORIGIN = "warn")
  expect_message(expect_null(onHeaders(req)), "boom")

  withr::local_envvar(SHINY_WEBSOCKET_CHECK_ORIGIN = "enforce")
  messages <- capture_messages(resp <- onHeaders(req))
  expect_match(messages, "boom", all = FALSE)
  expect_identical(resp$status, 403L)
})

test_that("parseWsHandshakeHost normalizes URLs and bare hosts", {
  expect_identical(
    parseWsHandshakeHost("https://example.com"),
    list(scheme = "https", hostname = "example.com", port = NULL)
  )
  expect_identical(
    parseWsHandshakeHost("http://localhost:8000"),
    list(scheme = "http", hostname = "localhost", port = 8000L)
  )
  expect_identical(
    parseWsHandshakeHost("example.com:8443"),
    list(scheme = NULL, hostname = "example.com", port = 8443L)
  )
  expect_identical(
    parseWsHandshakeHost("HTTPS://EXAMPLE.COM"),
    list(scheme = "https", hostname = "example.com", port = NULL)
  )
  expect_identical(
    parseWsHandshakeHost("http://user@example.com/path?q=1"),
    list(scheme = "http", hostname = "example.com", port = NULL)
  )
  expect_identical(
    parseWsHandshakeHost("http://[::1]:8000/"),
    list(scheme = "http", hostname = "::1", port = 8000L)
  )
  expect_null(parseWsHandshakeHost("null"))
  expect_null(parseWsHandshakeHost(""))
  expect_null(parseWsHandshakeHost("http://example.com:notaport"))
})

test_that("parseWsHandshakeHost follows the URL specs for ports", {
  # An empty port means the scheme's default (RFC 3986, WHATWG URL)
  expect_identical(
    parseWsHandshakeHost("example.com:"),
    list(scheme = NULL, hostname = "example.com", port = NULL)
  )
  expect_identical(
    parseWsHandshakeHost("http://[::1]:/"),
    list(scheme = "http", hostname = "::1", port = NULL)
  )
  expect_identical(
    parseWsHandshakeHost("example.com:65535"),
    list(scheme = NULL, hostname = "example.com", port = 65535L)
  )

  # Ports above 65535 are invalid, including ones that overflow an integer
  expect_null(parseWsHandshakeHost("example.com:65536"))
  for (value in c("example.com:99999999999", "[::1]:99999999999")) {
    expect_no_warning(expect_null(parseWsHandshakeHost(value)))
  }
})

test_that("malformed values never error", {
  expect_null(parseWsHandshakeHost("://"))
  expect_null(parseWsHandshakeHost(":"))
  expect_no_error(wsHandshakeOriginAllowed(list(
    HTTP_HOST = "example.com",
    HTTP_X_FORWARDED_PROTO = "",
    HTTP_ORIGIN = "https://example.com"
  )))
  withr::local_envvar(SHINY_WEBSOCKET_ALLOWED_ORIGINS = "https://[bad, ,://")
  expect_no_error(wsHandshakeOriginAllowed(list(
    HTTP_HOST = "example.com",
    HTTP_ORIGIN = "https://example.com"
  )))
})

test_that("off mode skips validation entirely", {
  withr::defer(handlerManager$clear())
  onHeaders <- handlerManager$createHttpuvApp()$onHeaders

  # Malformed headers that exercise the parser must be irrelevant when off
  withr::local_envvar(
    SHINY_WEBSOCKET_CHECK_ORIGIN = "off",
    SHINY_WEBSOCKET_ALLOWED_ORIGINS = "https://[bad, ,://"
  )
  expect_silent(expect_null(onHeaders(list(
    HTTP_UPGRADE = "websocket",
    HTTP_HOST = "example.com:",
    HTTP_X_FORWARDED_PROTO = "",
    HTTP_ORIGIN = "http://evil.example.com"
  ))))
})

test_that("schemeful allowlist entries require a scheme match", {
  withr::local_envvar(
    SHINY_WEBSOCKET_ALLOWED_ORIGINS = "https://embed.example.com"
  )
  expect_true(wsHandshakeOriginAllowed(list(
    HTTP_HOST = "localhost:8000",
    HTTP_ORIGIN = "https://embed.example.com"
  )))
  # The same host over http must NOT be trusted by an https entry
  expect_false(wsHandshakeOriginAllowed(list(
    HTTP_HOST = "localhost:8000",
    HTTP_ORIGIN = "http://embed.example.com"
  )))
})

test_that("bare allowlist entries match any scheme", {
  withr::local_envvar(SHINY_WEBSOCKET_ALLOWED_ORIGINS = "embed.example.com")
  expect_true(wsHandshakeOriginAllowed(list(
    HTTP_HOST = "localhost:8000",
    HTTP_ORIGIN = "https://embed.example.com"
  )))
  expect_true(wsHandshakeOriginAllowed(list(
    HTTP_HOST = "localhost:8000",
    HTTP_ORIGIN = "http://embed.example.com"
  )))
})

test_that("explicit default ports match their implicit form", {
  expect_true(wsHandshakeOriginAllowed(list(
    HTTP_HOST = "example.com:443",
    HTTP_ORIGIN = "https://example.com"
  )))
  expect_true(wsHandshakeOriginAllowed(list(
    HTTP_HOST = "example.com",
    HTTP_ORIGIN = "https://example.com:443"
  )))
  expect_true(wsHandshakeOriginAllowed(list(
    HTTP_HOST = "example.com:80",
    HTTP_ORIGIN = "http://example.com"
  )))
  expect_true(wsHandshakeOriginAllowed(list(
    HTTP_HOST = "example.com",
    HTTP_ORIGIN = "http://example.com:80"
  )))

  # Explicit default port in RS_SERVER_URL (e.g. written by an admin)
  withr::local_envvar(RS_SERVER_URL = "https://workbench.example.com:443/")
  expect_true(wsHandshakeOriginAllowed(list(
    HTTP_HOST = "localhost:8787",
    HTTP_ORIGIN = "https://workbench.example.com"
  )))
})

test_that("http origin is rejected when X-Forwarded-Proto is https", {
  # Untrusted http content on the same hostname must not match an https app
  expect_false(wsHandshakeOriginAllowed(list(
    HTTP_HOST = "example.com",
    HTTP_X_FORWARDED_PROTO = "https",
    HTTP_ORIGIN = "http://example.com"
  )))
  expect_true(wsHandshakeOriginAllowed(list(
    HTTP_HOST = "example.com",
    HTTP_X_FORWARDED_PROTO = "https",
    HTTP_ORIGIN = "https://example.com"
  )))
  # TLS terminated at a proxy that rewrites Host: X-F-Proto + X-F-Host
  expect_false(wsHandshakeOriginAllowed(list(
    HTTP_HOST = "127.0.0.1:8000",
    HTTP_X_FORWARDED_PROTO = "https",
    HTTP_X_FORWARDED_HOST = "example.com",
    HTTP_ORIGIN = "http://example.com"
  )))
  expect_true(wsHandshakeOriginAllowed(list(
    HTTP_HOST = "127.0.0.1:8000",
    HTTP_X_FORWARDED_PROTO = "https",
    HTTP_X_FORWARDED_HOST = "example.com",
    HTTP_ORIGIN = "https://example.com"
  )))
})

test_that("unknown request scheme matches any scheme", {
  # No X-Forwarded-Proto: the app may be behind a TLS-terminating proxy
  # that doesn't set it, so don't reject
  expect_true(wsHandshakeOriginAllowed(list(
    HTTP_HOST = "example.com",
    HTTP_ORIGIN = "https://example.com"
  )))
  expect_true(wsHandshakeOriginAllowed(list(
    HTTP_HOST = "example.com",
    HTTP_ORIGIN = "http://example.com"
  )))
})

test_that("request scheme check does not apply to the allowlist", {
  # An http-only embedder of an https app is a legitimate allowlist case
  withr::local_envvar(
    SHINY_WEBSOCKET_ALLOWED_ORIGINS = "http://embed.example.com"
  )
  expect_true(wsHandshakeOriginAllowed(list(
    HTTP_HOST = "app.example.com",
    HTTP_X_FORWARDED_PROTO = "https",
    HTTP_ORIGIN = "http://embed.example.com"
  )))
})

test_that("default-port normalization does not weaken port rejection", {
  expect_false(wsHandshakeOriginAllowed(list(
    HTTP_HOST = "example.com:8000",
    HTTP_ORIGIN = "http://example.com:9999"
  )))
  expect_false(wsHandshakeOriginAllowed(list(
    HTTP_HOST = "example.com:8000",
    HTTP_ORIGIN = "http://example.com"
  )))
  expect_false(wsHandshakeOriginAllowed(list(
    HTTP_HOST = "example.com:80",
    HTTP_ORIGIN = "https://example.com"
  )))
})
