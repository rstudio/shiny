# Defense against Cross-Site WebSocket Hijacking (CSWSH). Browsers are not
# bound by the same-origin policy for WebSocket connections, so any web page
# can connect to a Shiny app with the user's ambient authority (cookies, local
# network position); the server must verify that the handshake's `Origin`
# header matches the host the request was sent to.

# What to do with a WebSocket handshake request, given its Origin header and
# the enforcement mode (see wsCheckOriginMode): "allow", "warn" (allow, but
# log), or "reject". `req` is the Rook-style request environment.
wsHandshakeOriginAction <- function(req) {
  mode <- wsCheckOriginMode()
  if (mode == "off") {
    return("allow")
  }
  allowed <- tryCatch(
    wsHandshakeOriginAllowed(req),
    error = function(e) {
      # A bug in the check should neither take down every connection ("warn")
      # nor let a cross-origin one through ("enforce")
      message(
        "Error validating the WebSocket handshake Origin: ",
        conditionMessage(e)
      )
      mode != "enforce"
    }
  )
  if (allowed) {
    "allow"
  } else if (mode == "enforce") {
    "reject"
  } else {
    "warn"
  }
}

# Returns TRUE if a WebSocket handshake request should be allowed to proceed,
# based on its Origin header.
#
# Handshakes with no `Origin` header are allowed: browsers always send one, so
# an absent header means a non-browser client (hosting platform, load test).
# Posit Connect and Posit Connect Cloud depend on this: they rewrite `Host`
# to the app's local port, but browser sessions reach the app through a
# SockJS proxy, which opens the app's WebSocket itself, without an `Origin`.
# Otherwise the origin must match one of:
#
# * the request's `Host` header,
# * the first `X-Forwarded-Host` entry (set by reverse proxies that rewrite
#   `Host`),
# * `RS_SERVER_URL` or, in RStudio server mode, the URL recovered by
#   rstudioServerUrl() when the proxy rewrites `Host` to `localhost:<port>`,
# * the `SHINY_WEBSOCKET_ALLOWED_ORIGINS` environment variable
#   (comma-separated; full origins or bare `host[:port]`).
#
# Hostnames match case-insensitively; ports match after normalizing defaults
# (80 for http/ws, 443 for https/wss). `Host`/`X-Forwarded-Host` carry no
# scheme, so they take the effective request scheme (see
# wsEffectiveRequestScheme); candidates written with a scheme only match
# origins with the same scheme.
wsHandshakeOriginAllowed <- function(req) {
  origin <- req$HTTP_ORIGIN
  if (is.null(origin) || !nzchar(origin)) {
    return(TRUE)
  }

  originHost <- parseWsHandshakeHost(origin)
  if (is.null(originHost)) {
    # Unparseable or opaque origin (e.g. the literal "null" origin)
    return(FALSE)
  }

  effectiveScheme <- wsEffectiveRequestScheme(req)

  # Request-host candidates carry no scheme of their own; bind them to the
  # effective request scheme when it is known. Allowlist candidates keep
  # whatever scheme they were written with (bare host[:port] entries match
  # any scheme).
  # Trust only the first (client-facing) entry of an X-Forwarded-Host
  # chain; later entries are internal proxy hops (same convention as
  # wsEffectiveRequestScheme).
  requestHosts <- c(
    req$HTTP_HOST,
    utils::head(splitCommaList(req$HTTP_X_FORWARDED_HOST), 1)
  )
  allowlist <- c(rstudioServerUrl(), wsAllowedOrigins())

  candidates <- list()
  for (value in requestHosts) {
    parsed <- parseWsHandshakeHost(value)
    if (is.null(parsed)) {
      next
    }
    if (!is.null(effectiveScheme)) {
      parsed$scheme <- effectiveScheme
    }
    candidates[[length(candidates) + 1]] <- parsed
  }
  for (value in allowlist) {
    parsed <- parseWsHandshakeHost(value)
    if (!is.null(parsed)) {
      candidates[[length(candidates) + 1]] <- parsed
    }
  }

  for (candidateHost in candidates) {
    if (wsHostsMatch(originHost, candidateHost)) {
      return(TRUE)
    }
  }
  FALSE
}

# The scheme the app is effectively served over, or NULL when unknown.
# httpuv does not terminate TLS, so `X-Forwarded-Proto` (set by proxies, not
# controllable by browser-based attackers) is the only source.
wsEffectiveRequestScheme <- function(req) {
  proto <- req$HTTP_X_FORWARDED_PROTO
  if (is.null(proto) || length(proto) == 0 || !nzchar(proto[[1]])) {
    return(NULL)
  }
  proto <- tolower(trimws(strsplit(proto[[1]], ",", fixed = TRUE)[[1]][[1]]))
  if (proto %in% c("http", "https")) {
    proto
  } else {
    NULL
  }
}

# Whether an allowed `candidate` host matches the request's `origin` host
# (both from parseWsHandshakeHost). Hostnames compare case-insensitively;
# ports compare after normalizing default ports; a candidate with an
# explicit scheme requires the origin's scheme to match.
wsHostsMatch <- function(origin, candidate) {
  if (origin$hostname != candidate$hostname) {
    return(FALSE)
  }
  if (
    !is.null(candidate$scheme) && !identical(candidate$scheme, origin$scheme)
  ) {
    return(FALSE)
  }
  originPort <- origin$port %||% wsDefaultPort(origin$scheme)
  candidatePort <- candidate$port %||%
    wsDefaultPort(candidate$scheme %||% origin$scheme)
  identical(originPort, candidatePort)
}

wsDefaultPort <- function(scheme) {
  if (is.null(scheme)) {
    return(NULL)
  }
  if (scheme %in% c("http", "ws")) {
    return(80L)
  }
  if (scheme %in% c("https", "wss")) {
    return(443L)
  }
  NULL
}

# The current enforcement mode for WebSocket origin validation: "enforce"
# (the default; reject cross-origin handshakes with HTTP 403), "warn" (allow
# but log a message), or "off" (allow silently). Set via the
# `SHINY_WEBSOCKET_CHECK_ORIGIN` environment variable (case-insensitive).
# Unrecognized values are treated as the default ("enforce").
wsCheckOriginMode <- function() {
  value <- tolower(trimws(Sys.getenv("SHINY_WEBSOCKET_CHECK_ORIGIN")))
  if (value %in% c("warn", "off")) {
    value
  } else {
    "enforce"
  }
}

# The client picks the Origin header, so cross-origin handshakes are logged
# once per origin per process, and only for this many distinct origins.
wsOriginLogLimit <- 100L

# Logs that a WebSocket handshake's Origin does not match the request host.
# `action` is "reject" or "warn" (see wsHandshakeOriginAction).
logCrossOriginOnce <- function(req, action) {
  origin <- req$HTTP_ORIGIN %||% ""
  logged <- .globals$wsOriginsLogged %||% character(0)
  if (origin %in% logged || length(logged) > wsOriginLogLimit) {
    return()
  }
  .globals$wsOriginsLogged <- c(logged, origin)
  if (length(logged) == wsOriginLogLimit) {
    message(
      "Cross-origin WebSocket connections from more than ",
      wsOriginLogLimit,
      " distinct origins; further messages about them are suppressed."
    )
    return()
  }
  message(crossOriginMessage(req, action))
}

# Written for whoever is looking at an app that grayed out: what happened,
# then how to fix it. The request headers go last, so an admin can tell a
# proxy that doesn't forward the public host from a real cross-origin request.
crossOriginMessage <- function(req, action) {
  origin <- req$HTTP_ORIGIN %||% ""
  # Only an origin the check can parse can be allowed (not e.g. "null")
  allowable <- !is.null(parseWsHandshakeHost(origin))
  toAllowlist <- " to the SHINY_WEBSOCKET_ALLOWED_ORIGINS environment variable."
  positronVersion <- outdatedPositronServerVersion()
  refused <- if (action == "reject") {
    "Shiny refused"
  } else {
    "Shiny would have refused"
  }
  allowedByWarn <- if (action == "warn") {
    " It was allowed only because SHINY_WEBSOCKET_CHECK_ORIGIN=warn."
  }

  if (!is.null(positronVersion)) {
    what <- paste0(
      refused,
      " this app's connection.",
      allowedByWarn,
      " Positron ",
      positronVersion,
      " doesn't tell apps which address you opened them at, so Shiny can't ",
      "tell the app's own page from another website."
    )
    fix <- paste0(
      "To fix this, update Positron to 2026.12.0 or later.",
      if (allowable) {
        paste0(
          " Until then, if ",
          origin,
          " is your Positron address, add it",
          toAllowlist
        )
      }
    )
  } else if (
    allowable && Sys.getenv("RSTUDIO_PROGRAM_MODE") == "server" &&
    !nzchar(rstudioServerUrl())
  ) {
    what <- paste0(
      refused,
      " a connection to this app from a page at ", origin, ". Shiny couldn't ",
      "find your RStudio session's address to compare it with, which can ",
      "happen after you restart R in RStudio on Posit Workbench.",
      allowedByWarn
    )
    fix <- paste0(
      "If that page is your own app",
      if (action == "reject") " (it loads, then grays out)",
      ", refresh your RStudio browser tab and run the app again. If you ",
      "launched the app from the Terminal pane, open a new Terminal first.",
      "\n\nIf refreshing doesn't help and ", origin, " is your RStudio server ",
      "address, add it", toAllowlist
    )
  } else {
    what <- paste0(
      refused,
      " a connection to this app from a page at ",
      origin,
      ", because it doesn't match the app's own address. This stops other ",
      "websites from connecting to your app.",
      allowedByWarn
    )
    fix <- if (allowable) {
      paste0(
        "If that page is your own app",
        if (action == "reject") " (it loads, then grays out)",
        ", a proxy in front of the app is probably hiding its address. To fix ",
        "this, have the proxy send the original host in the X-Forwarded-Host ",
        "header, or add ",
        origin,
        toAllowlist
      )
    }
  }

  forwarded <- if (is.null(req$HTTP_X_FORWARDED_HOST)) {
    "no X-Forwarded-Host"
  } else {
    paste("X-Forwarded-Host", sQuote(req$HTTP_X_FORWARDED_HOST))
  }
  details <- paste0(
    "(Request headers: Origin ",
    sQuote(origin),
    ", Host ",
    sQuote(req$HTTP_HOST %||% ""),
    ", ",
    forwarded,
    ".)"
  )
  paste(c(what, fix, details), collapse = "\n\n")
}

# In server mode, RStudio can lose RS_SERVER_URL after Restart R but retains
# the browser URL used by rstudioapi::translateLocalUrl(). Ask RStudio
# directly so this also works when the app doesn't have rstudioapi installed.
rstudioServerUrl <- function() {
  url <- Sys.getenv("RS_SERVER_URL")
  if (nzchar(url) || Sys.getenv("RSTUDIO_PROGRAM_MODE") != "server") {
    return(url)
  }

  localUrl <- getShinyOption("appUrl")
  if (is.null(localUrl)) {
    return("")
  }

  url <- tryCatch({
    translate <- get(
      ".rs.api.translateLocalUrl",
      envir = as.environment("tools:rstudio"),
      inherits = FALSE
    )
    translate(localUrl, absolute = TRUE)
  }, error = function(e) NULL)
  if (!rlang::is_string(url) || url == localUrl || !grepl("^https?://", url)) {
    return("")
  }
  url
}

# The version of Positron running in a browser, if it's older than 2026.12.0;
# otherwise NULL. Before 2026.12.0, Positron previewed apps through a proxy
# that rewrote `Host` without setting `X-Forwarded-Host`, so the app's own
# page was rejected (posit-dev/positron#17445). Positron sets these variables
# in its consoles, and in its terminals when shell integration is on (the
# default).
outdatedPositronServerVersion <- function() {
  if (!identical(Sys.getenv("POSITRON_MODE"), "server")) {
    return(NULL)
  }
  version <- Sys.getenv("POSITRON_VERSION")
  parsed <- package_version(version, strict = FALSE)
  if (is.na(parsed) || parsed >= "2026.12.0") {
    return(NULL)
  }
  version
}

wsAllowedOrigins <- function() {
  splitCommaList(Sys.getenv("SHINY_WEBSOCKET_ALLOWED_ORIGINS", ""))
}

splitCommaList <- function(value) {
  value <- paste(value %||% "", collapse = ",")
  if (!nzchar(value)) {
    return(character(0))
  }
  trimws(strsplit(value, ",", fixed = TRUE)[[1]])
}

# Parses a URL or bare `host[:port]` into a normalized
# list(scheme = <lowercase or NULL>, hostname = <lowercase>, port = <integer
# or NULL>). Returns NULL when the value has no hostname (e.g. the opaque
# origin "null").
parseWsHandshakeHost <- function(value) {
  value <- trimws(value)
  if (!nzchar(value) || tolower(value) == "null") {
    # Empty or the opaque origin "null" (e.g. sandboxed frames)
    return(NULL)
  }
  scheme <- NULL
  if (grepl("^[A-Za-z][A-Za-z0-9+.-]*://", value)) {
    scheme <- tolower(sub("^([A-Za-z][A-Za-z0-9+.-]*)://.*$", "\\1", value))
  }
  value <- sub("^[A-Za-z][A-Za-z0-9+.-]*://", "", value)
  value <- sub("[/?#].*$", "", value)
  value <- sub("^[^@]*@", "", value)

  # Bracketed IPv6 literal, or a hostname without colons (a bare IPv6 literal
  # is not valid in Host/Origin); each optionally followed by `:port`
  match <- regmatches(
    value,
    regexec("^(?:\\[([^]]*)\\]|([^:]*))(?::(.*))?$", value, perl = TRUE)
  )[[1]]
  if (length(match) == 0) {
    return(NULL)
  }
  hostname <- paste0(match[[2]], match[[3]])
  if (!nzchar(hostname)) {
    return(NULL)
  }

  # An empty port means the scheme's default, as in RFC 3986 and the WHATWG
  # URL spec. The digit limit also keeps as.integer() from overflowing.
  port <- NULL
  if (nzchar(match[[4]])) {
    if (!grepl("^[0-9]{1,5}$", match[[4]])) {
      return(NULL)
    }
    port <- as.integer(match[[4]])
    if (port > 65535L) {
      return(NULL)
    }
  }

  list(scheme = scheme, hostname = tolower(hostname), port = port)
}

# TRUE if the request is a WebSocket upgrade request.
isWebSocketUpgrade <- function(req) {
  upgrade <- req$HTTP_UPGRADE
  !is.null(upgrade) && tolower(upgrade) == "websocket"
}

# A Rook response that rejects a WebSocket handshake before the upgrade.
# Browsers never show the body (not even in DevTools), so it only points
# non-browser clients to the log message, which explains how to fix it.
wsOriginRejectedResponse <- function() {
  list(
    status = 403L,
    headers = list("Content-Type" = "text/plain"),
    body = paste0(
      "Forbidden: cross-origin WebSocket connection refused. ",
      "See the app's log for details."
    )
  )
}
