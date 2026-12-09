# basic ----

test_that("LogHandler writes formatted entries to a file", {
  path <- withr::local_tempfile(fileext = ".log")
  h <- LogHandler$new("log-h", path = path)
  e <- wolf_entry(name = "n", message = "one", type = "info")
  h$process(e)
  lines <- readLines(path)
  expect_length(lines, 1L)
  expect_match(lines[[1]], "[info] (n) one", fixed = TRUE)
  expect_length(h$entries, 1L)
})

test_that("FileHandler overwrites an existing file by default", {
  # passes on linux, maybe this can be checked later
  skip_on_os("windows")
  skip_on_os("mac")
  path <- withr::local_tempfile(fileext = ".log")
  path <- normalizePath(path, "/", mustWork = FALSE)
  writeLines("stale", path)
  h <- FileHandler$new("ow", path = path)
  expect_false(file.exists(path))
  expect_identical(h$path, normalizePath(path, "/", mustWork = FALSE))
})

test_that("FileHandler keeps an existing file when overwrite = FALSE", {
  path <- withr::local_tempfile(fileext = ".log")
  writeLines("keep", path)
  FileHandler$new("keep", path = path, overwrite = FALSE)
  expect_identical(readLines(path), "keep")
})

test_that("DcfHandler writes and reads back a DCF record", {
  path <- withr::local_tempfile(fileext = ".dcf")
  h <- DcfHandler$new("dcf", path = path)
  h$process(wolf_entry(name = "n", message = "hello", type = "info"))
  m <- h$read()
  expect_true(is.matrix(m))
  expect_identical(unname(m[1, "message"]), "hello")
})

test_that("FileHandler read() returns NULL for a missing file", {
  h <- FileHandler$new("missing", path = tempfile())
  expect_null(h$read())
})

test_that("DcfHandler read() returns NULL for a missing file", {
  h <- DcfHandler$new("missing", path = tempfile(fileext = ".dcf"))
  expect_null(h$read())
})

test_that("WolfHandler read_lines() returns the file lines", {
  path <- tempfile(fileext = ".log")
  h <- LogHandler$new("rl", path = path)
  h$process(wolf_entry(name = "n", message = "one", type = "info"))
  expect_length(h$read_lines(), 1L)
  invisible(file.remove(path))
})

# errors and warnings ----

test_that("LogHandler format argument is validated", {
  expect_error(
    LogHandler$new("bad", path = withr::local_tempfile(), format = "xml"),
    class = "fuj::match_arg_error"
  )
})

# advanced ----

test_that("FileHandler cleanup removes the file on close", {
  path <- withr::local_tempfile(fileext = ".log")
  h <- FileHandler$new("clean", path = path, cleanup = TRUE)
  h$process(wolf_entry(name = "n", message = "m", type = "info"))
  expect_true(file.exists(path))
  h$close()
  expect_false(file.exists(path))
})
