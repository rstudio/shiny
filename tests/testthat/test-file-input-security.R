# A file input's `datapath` must be a file the session wrote. The session
# records every file it writes (uploads, and files restored from a bookmark). A
# client input value may only name those files, so a client can't point app
# code or a bookmark save at any other file on the server.

make_session <- function() {
  ws <- list(request = list(), send = function(...) NULL, close = function() NULL)
  ShinySession$new(ws)
}

# Upload one file through the session's real upload context; return its info.
upload_file <- function(session, content = "safe") {
  ctx <- session$.__enclos_env__$private$fileUploadContext
  job_id <- ctx$createUploadOperation(
    list(list(name = "a.txt", size = nchar(content), type = "text/plain"))
  )
  op <- ctx$getUploadOperation(job_id)
  op$fileBegin()
  op$fileChunk(charToRaw(content))
  op$fileEnd()
  op$finish()
}

# Send `value` for input `doc` the way a client `update` message does.
send_input <- function(session, value, name = "doc") {
  withReactiveDomain(session, {
    data <- applyInputHandlers(setNames(list(value), name), session)
    session$manageInputs(data, now = TRUE)
  })
}

doc_value <- function(session) {
  isolate(session$input$doc)
}

test_that("a forged datapath is rejected", {
  forged <- list(
    list(name = "a.txt", size = 1, type = "text/plain", datapath = "/etc/hosts"),
    list(datapath = "/etc/hosts"),
    # A list of file infos is flattened to a named vector by the input handler
    list(list(name = "a.txt", datapath = "/etc/hosts")),
    # One forged path rejects the whole value
    list(name = c("a.txt", "b.txt"), datapath = list(NULL, "/etc/hosts")),
    # Non-string paths still name something
    list(datapath = 3)
  )
  for (value in forged) {
    session <- make_session()
    expect_error(send_input(session, value), "datapath")
    expect_null(doc_value(session))
  }
})

test_that("a forged datapath is rejected after a real upload", {
  session <- make_session()
  owned <- upload_file(session)$datapath
  expect_error(
    send_input(session, list(datapath = list(owned, "/etc/hosts"))),
    "datapath"
  )
})

test_that("a forged datapath can't hide under a typed input", {
  # The "shiny.password" handler passes values through unchanged
  session <- make_session()
  expect_error(
    send_input(session, list(datapath = "/etc/hosts"), "doc:shiny.password"),
    "datapath"
  )
  expect_null(doc_value(session))
})

test_that("a forged datapath can't hide under a longer name", {
  # With no exact `datapath`, `input$doc$datapath` partially matches
  # `datapath_`, so app code would still read the forged path
  forged <- list(
    list(name = "a.txt", datapath_ = "/etc/hosts"),
    list(list(name = "a.txt", datapathInfo = "/etc/hosts"))
  )
  for (value in forged) {
    session <- make_session()
    expect_error(send_input(session, value), "datapath")
    expect_null(doc_value(session))
  }
})

test_that("a varSelectInput() value is accepted", {
  # The "shiny.symbol" handler turns the value into a symbol, which can't be
  # subset by name
  session <- make_session()
  send_input(session, "mpg", "doc:shiny.symbol")
  expect_identical(doc_value(session), as.symbol("mpg"))
})

test_that("all files from a bookmarked file input are restored", {
  restore_dir <- withr::local_tempdir()
  writeLines("first", file.path(restore_dir, "0.txt"))
  writeLines("second", file.path(restore_dir, "1.txt"))
  session <- make_session()
  value <- list(
    name = list("a.txt", "b.txt"),
    datapath = list("0.txt", "1.txt")
  )
  ctx <- RestoreContext$new()
  ctx$dir <- restore_dir
  withRestoreContext(ctx, send_input(session, value, "doc:shiny.file"))
  paths <- doc_value(session)$datapath
  contents <- vapply(paths, readLines, character(1), USE.NAMES = FALSE)
  expect_equal(contents, c("first", "second"))
})

test_that("one invalid filename rejects the whole bookmarked file input", {
  ctx <- RestoreContext$new()
  ctx$dir <- withr::local_tempdir()
  writeLines("first", file.path(ctx$dir, "0.txt"))
  invalid <- list(
    list(datapath = list()),
    list(datapath = list("")),
    list(datapath = list("0.txt", NA_character_)),
    list(datapath = list("0.txt", "../1.txt")),
    list(name = list("a.txt", "b.txt"), datapath = list("0.txt", NULL))
  )
  for (value in invalid) {
    session <- make_session()
    expect_error(
      withRestoreContext(ctx, send_input(session, value, "doc:shiny.file")),
      "file input path"
    )
    expect_null(doc_value(session))
  }
})

test_that("a datapath the session wrote is accepted", {
  session <- make_session()
  owned <- upload_file(session)$datapath
  send_input(session, list(name = "a.txt", datapath = owned))
  expect_equal(doc_value(session)$datapath, owned)
})

test_that("other values are accepted", {
  others <- list(
    list("a", "b"),
    list(name = "a.txt"),
    list(path = "/etc/hosts"),
    "/etc/hosts",
    NULL,
    # Only a top-level `datapath` is checked
    list(files = list(datapath = "/etc/hosts")),
    # A null `datapath` names no file
    list(name = "a.txt", datapath = NULL)
  )
  for (value in others) {
    session <- make_session()
    expect_no_error(send_input(session, value))
  }
})

test_that("a real upload sets the input", {
  session <- make_session()
  ctx <- session$.__enclos_env__$private$fileUploadContext
  job_id <- ctx$createUploadOperation(
    list(list(name = "a.txt", size = 4, type = "text/plain"))
  )
  op <- ctx$getUploadOperation(job_id)
  op$fileBegin()
  op$fileChunk(charToRaw("safe"))
  op$fileEnd()
  withReactiveDomain(session, session$`@uploadEnd`(job_id, "doc"))
  expect_equal(readLines(doc_value(session)$datapath, warn = FALSE), "safe")
})

test_that("the bookmark serializer only copies files the session wrote", {
  session <- make_session()
  owned <- upload_file(session)
  state_dir <- withr::local_tempdir()
  owns <- session$.__enclos_env__$private$fileUploadContext$owns

  saved <- serializerFileInput(owned, state_dir, owns = owns)
  expect_equal(saved$datapath, basename(owned$datapath))
  expect_true(file.exists(file.path(state_dir, basename(owned$datapath))))

  forged <- data.frame(name = "hosts", datapath = "/etc/hosts")
  expect_error(serializerFileInput(forged, state_dir, owns = owns), "datapath")
  expect_false(file.exists(file.path(state_dir, "hosts")))
})
