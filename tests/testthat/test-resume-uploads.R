upload_value <- function(dir, ...) {
  contents <- c(...)
  paths <- vapply(seq_along(contents), function(i) {
    # Unique per call: two inputs must not share a source file.
    p <- tempfile(sprintf("u%d-", i), tmpdir = dir, fileext = ".csv"); writeLines(contents[[i]], p); p
  }, character(1))
  data.frame(name = basename(paths), size = file.size(paths), type = "text/csv",
             datapath = paths, stringsAsFactors = FALSE)
}

test_that("the plan keeps uploads in input order within the budget and omits the rest", {
  dir <- withr::local_tempdir()
  fileInputs <- list(a = upload_value(dir, "aaaa"), b = upload_value(dir, "bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb"), c = upload_value(dir, "cc"))
  plan <- snapshot_upload_plan(fileInputs, budget = 12)
  expect_identical(names(plan$keep), c("a", "c"))
  expect_identical(plan$omitted, "b")
  expect_match(plan$keep$a, "^a-1-[0-9a-f]{8}\\.csv$")
})

test_that("uploads are copied once beside the record, datapaths rewritten, stale copies removed", {
  dir <- withr::local_tempdir()
  files <- file.path(dir, "k-files")
  rec <- list(fileInputs = list(a = upload_value(dir, "first")), uploads = NULL)
  rec$uploads <- snapshot_upload_plan(rec$fileInputs, Inf)$keep
  out <- snapshot_write_uploads(rec, files)
  expect_identical(out$fileInputs$a$datapath, rec$uploads$a)
  expect_identical(readLines(file.path(files, out$fileInputs$a$datapath)), "first")
  mtime <- file.mtime(file.path(files, out$fileInputs$a$datapath))
  Sys.sleep(1.1)
  snapshot_write_uploads(rec, files)
  expect_identical(file.mtime(file.path(files, out$fileInputs$a$datapath)), mtime)   # not copied again
  rec2 <- list(fileInputs = list(a = upload_value(dir, "second")))
  rec2$uploads <- snapshot_upload_plan(rec2$fileInputs, Inf)$keep
  snapshot_write_uploads(rec2, files)
  expect_length(list.files(files), 2)                   # nothing removed before the record is written
  snapshot_prune_uploads(files, unlist(rec2$uploads, use.names = FALSE))
  expect_length(list.files(files), 1)
  expect_false(file.exists(file.path(files, out$fileInputs$a$datapath)))
})

test_that("restoring copies each upload out of the record's files; a missing file restores as NULL", {
  dir <- withr::local_tempdir()
  files <- file.path(dir, "k-files")
  rec <- list(fileInputs = list(a = upload_value(dir, "x", "y")))
  rec$uploads <- snapshot_upload_plan(rec$fileInputs, Inf)$keep
  rec <- snapshot_write_uploads(rec, files)
  # The `shiny.file` handler records the copies it makes in the session's
  # upload context, which MockShinySession doesn't provide.
  s <- MockShinySession$new()
  uploadContext <- FileUploadContext$new()
  s$`@fileUploadContext` <- function() uploadContext
  s$restoreContext <- local({ ctx <- RestoreContext$new(); ctx$set(active = FALSE, dir = files); ctx })
  restored <- snapshot_restore_uploads(rec, s)
  expect_identical(nrow(restored$fileInputs$a), 2L)
  expect_true(all(file.exists(restored$fileInputs$a$datapath)))
  expect_false(any(startsWith(restored$fileInputs$a$datapath, files)))   # a copy, not the record's file
  unlink(files, recursive = TRUE)
  expect_null(snapshot_restore_uploads(rec, s)$fileInputs$a)
})
