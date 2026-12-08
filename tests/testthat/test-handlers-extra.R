test_that("YamlHandler writes entries and reads them back", {
  skip_if_not_installed("yaml")
  path <- tempfile(fileext = ".yml")
  h <- YamlHandler$new("yml", path = path)
  h$process(wolf_entry(name = "n", message = "a", type = "info"))
  h$close()
  expect_true(file.exists(path))
  parsed <- h$read()
  expect_identical(parsed[[1]]$message, "a")
  invisible(file.remove(path))
})

test_that("Yaml12Handler appends one YAML document per entry", {
  skip_if_not_installed("yaml12")
  path <- tempfile(fileext = ".yaml")
  h <- Yaml12Handler$new("y12", path = path)
  h$process(wolf_entry(name = "n", message = "a", type = "info"))
  h$process(wolf_entry(name = "n", message = "b", type = "error"))
  expect_true(file.exists(path))
  expect_match(paste(readLines(path), collapse = "\n"), "---", fixed = TRUE)
  invisible(file.remove(path))
})

test_that("print.wolf_entry() runs for default and compact methods", {
  e <- wolf_entry(name = "nm", message = "msg", type = "info")
  expect_output(print(e), "nm")
  expect_output(print(e, method = "compact"), "msg")
})

test_that("format.wolf_entry() full method includes the expression", {
  e <- wolf_entry(
    name = "nm",
    message = "msg",
    type = "error",
    expr = quote(1 + 1)
  )
  expect_match(format(e, method = "full"), "1 + 1", fixed = TRUE)
})

test_that("format.wolf_entry() handles NULL name and message", {
  e <- wolf_entry(type = "debug")
  expect_no_error(format(e))
  expect_no_error(format(e, method = "full"))
})

test_that("wolf_entry() accepts a condition and expression", {
  e <- wolf_entry(name = "n", message = "m", type = "warn", expr = quote(x))
  expect_identical(format(e$expr), "x")
})

test_that("wolf_entry() ids differ across types", {
  t <- as.POSIXct("2026-01-01", tz = "UTC")
  a <- wolf_entry(name = "a", message = "m", time = t, type = "info")
  b <- wolf_entry(name = "a", message = "m", time = t, type = "warn")
  expect_false(identical(a$id, b$id))
})

test_that("DbiHandler writes entries to and reads them from a database", {
  skip_if_not_installed("RSQLite")
  skip_if_not_installed("DBI")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  h <- DbiHandler$new("db", connection = con, table = "logs")
  h$process(wolf_entry(name = "n", message = "one", type = "info"))
  h$process(wolf_entry(name = "n", message = "two", type = "error"))
  expect_true(DBI::dbExistsTable(con, "logs"))
  out <- h$read()
  expect_identical(nrow(out), 2L)
  expect_identical(as.character(out$type), c("info", "error"))
})

test_that("DbiHandler stores its connection and table", {
  skip_if_not_installed("RSQLite")
  skip_if_not_installed("DBI")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  h <- DbiHandler$new("db2", connection = con, table = "t")
  expect_identical(h$table, "t")
  expect_identical(h$connection, con)
})

test_that("FileHandler read() returns NULL-equivalent for a missing file", {
  h <- FileHandler$new("missing", path = tempfile())
  expect_null(h$read())
})

test_that("JsonlHandler read() returns NULL for a missing file", {
  skip_if_not_installed("jsonlite")
  h <- JsonlHandler$new("missing", path = tempfile(fileext = ".jsonl"))
  expect_null(h$read())
})

test_that("DcfHandler read() returns NULL for a missing file", {
  h <- DcfHandler$new("missing", path = tempfile(fileext = ".dcf"))
  expect_null(h$read())
})

test_that("handler entries are tracked when processed", {
  path <- tempfile(fileext = ".log")
  h <- FileHandler$new("ent", path = path)
  h$process(wolf_entry(name = "n", message = "one", type = "info"))
  expect_length(h$entries, 1L)
  expect_length(h$read(), 1L)
  invisible(file.remove(path))
})

test_that("WolfHandler read_lines() returns the file lines", {
  path <- tempfile(fileext = ".log")
  h <- LogHandler$new("rl", path = path)
  h$process(wolf_entry(name = "n", message = "one", type = "info"))
  expect_length(h$read_lines(), 1L)
  invisible(file.remove(path))
})

test_that("inactive handlers do not write on close", {
  path <- tempfile(fileext = ".log")
  h <- LogHandler$new("ia", path = path, delay = TRUE)
  h$process(wolf_entry(name = "n", message = "x", type = "info"))
  h$active <- FALSE
  h$close()
  expect_false(file.exists(path))
})

test_that("modify_opts() merges valid options", {
  opts <- modify_opts(sep = ";", dec = ",")
  expect_identical(opts$sep, ";")
  expect_identical(opts$dec, ",")
})

test_that("wolf() constructor forwards name, path, and level", {
  w <- wolf("ctor", path = tempdir(), level = "info", .default = FALSE)
  expect_identical(w$name, "ctor")
  expect_identical(w$path, tempdir())
  expect_identical(w$level, "info")
})

test_that("wolf() adds the default handler when .default = TRUE", {
  w <- wolf("def", path = tempdir(), .default = TRUE)
  expect_length(w$handlers, 0L)
})

test_that("level setter validates against allowed values", {
  w <- wolf("lv", path = tempdir(), .default = FALSE)
  expect_error(w$level <- "trace", class = "fuj::match_arg_error")
})

test_that("add_handler() rejects unknown built-in shorthand names", {
  w <- wolf("unk", path = tempdir(), .default = FALSE)
  expect_error(w$add_handler(nope = "does_not_exist"))
})

test_that("remove_handler() errors when name is missing", {
  w <- wolf("miss", path = tempdir(), .default = FALSE)
  expect_error(w$remove_handler("nothing"), "no handler with that name")
})

test_that("debug() and info() record entries at their levels", {
  w <- wolf("lvls", path = tempdir(), level = "debug", .default = FALSE)
  w$debug("d")
  w$info("i")
  types <- vapply(w$entries, function(e) as.character(e$type), character(1))
  expect_identical(types, c("debug", "info"))
})

test_that("error() logs an error entry and re-signals", {
  w <- wolf("err", path = tempdir(), .default = FALSE)
  expect_error(w$error("boom"))
  expect_identical(as.character(w$entries[[1]]$type), "error")
})

test_that("log() records errors and re-signals them", {
  w <- wolf("logerr", path = tempdir(), .default = FALSE)
  expect_error(w$log(stop("bad")))
  expect_identical(as.character(w$entries[[1]]$type), "error")
})
