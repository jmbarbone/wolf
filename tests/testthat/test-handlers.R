test_that("LogHandler writes formatted entries to a file", {
  path <- tempfile(fileext = ".log")
  h <- LogHandler$new("log-h", path = path)
  e <- wolf_entry(name = "n", message = "one", type = "info")
  h$process(e)
  lines <- readLines(path)
  expect_length(lines, 1L)
  expect_match(lines[[1]], "[info] (n) one", fixed = TRUE)
  expect_length(h$entries, 1L)
  invisible(file.remove(path))
})

test_that("LogHandler format argument is validated", {
  expect_error(LogHandler$new("bad", path = tempfile(), format = "xml"))
})

test_that("FileHandler overwrites an existing file by default", {
  path <- tempfile(fileext = ".log")
  writeLines("stale", path)
  h <- FileHandler$new("ow", path = path)
  expect_false(file.exists(path))
  expect_identical(h$path, normalizePath(path, "/", mustWork = FALSE))
})

test_that("FileHandler keeps an existing file when overwrite = FALSE", {
  path <- tempfile(fileext = ".log")
  writeLines("keep", path)
  FileHandler$new("keep", path = path, overwrite = FALSE)
  expect_identical(readLines(path), "keep")
  invisible(file.remove(path))
})

test_that("FileHandler cleanup removes the file on close", {
  path <- tempfile(fileext = ".log")
  h <- FileHandler$new("clean", path = path, cleanup = TRUE)
  h$process(wolf_entry(name = "n", message = "m", type = "info"))
  expect_true(file.exists(path))
  h$close()
  expect_false(file.exists(path))
})

test_that("delayed handlers queue entries until closed", {
  path <- tempfile(fileext = ".log")
  h <- LogHandler$new("delay", path = path, delay = TRUE)
  h$process(wolf_entry(name = "n", message = "a", type = "info"))
  h$process(wolf_entry(name = "n", message = "b", type = "info"))
  expect_length(h$queued, 2L)
  expect_false(file.exists(path))
  h$close()
  expect_length(readLines(path), 2L)
  expect_length(h$queued, 0L)
  invisible(file.remove(path))
})

test_that("inactive handlers ignore entries", {
  path <- tempfile(fileext = ".log")
  h <- LogHandler$new("off", path = path)
  h$active <- FALSE
  h$process(wolf_entry(name = "n", message = "x", type = "info"))
  expect_length(h$entries, 0L)
  expect_false(file.exists(path))
})

test_that("handler names are stored", {
  h <- LogHandler$new("named", path = tempfile())
  expect_identical(h$name, "named")
})

test_that("TableHandler writes a header and one row per entry", {
  path <- tempfile(fileext = ".txt")
  h <- TableHandler$new("tbl", path = path)
  h$process(wolf_entry(name = "n", message = "one", type = "info"))
  h$process(wolf_entry(name = "n", message = "two", type = "warn"))
  lines <- readLines(path)
  expect_length(lines, 3L)
  expect_match(lines[[1]], "time type name message", fixed = TRUE)
  invisible(file.remove(path))
})

test_that("CsvHandler writes comma-separated output readable by read()", {
  path <- tempfile(fileext = ".csv")
  h <- CsvHandler$new("csv", path = path)
  h$process(wolf_entry(name = "n", message = "hi, there", type = "info"))
  df <- h$read()
  expect_identical(nrow(df), 1L)
  expect_identical(df$message, "hi, there")
  invisible(file.remove(path))
})

test_that("TsvHandler and Tsv2Handler use tab and pipe separators", {
  p1 <- tempfile(fileext = ".tsv")
  p2 <- tempfile(fileext = ".tsv2")
  TsvHandler$new("tsv", path = p1)$process(
    wolf_entry(name = "n", message = "m", type = "info")
  )
  Tsv2Handler$new("tsv2", path = p2)$process(
    wolf_entry(name = "n", message = "m", type = "info")
  )
  expect_match(readLines(p1)[[1]], "\t", fixed = TRUE)
  expect_match(readLines(p2)[[1]], "|", fixed = TRUE)
  invisible(file.remove(c(p1, p2)))
})

test_that("modify_opts() rejects unknown options", {
  expect_error(modify_opts(not_an_option = 1), "Invalid table option")
})

test_that("JsonlHandler writes one JSON object per line and reads them back", {
  skip_if_not_installed("jsonlite")
  path <- tempfile(fileext = ".jsonl")
  h <- JsonlHandler$new("jsonl", path = path)
  h$process(wolf_entry(name = "n", message = "a", type = "info"))
  h$process(wolf_entry(name = "n", message = "b", type = "error"))
  expect_length(readLines(path), 2L)
  parsed <- h$read()
  expect_length(parsed, 2L)
  expect_identical(parsed[[2]]$type, "error")
  invisible(file.remove(path))
})

test_that("JsonHandler saves all entries on close", {
  skip_if_not_installed("jsonlite")
  path <- tempfile(fileext = ".json")
  h <- JsonHandler$new("json", path = path)
  h$process(wolf_entry(name = "n", message = "a", type = "info"))
  h$close()
  expect_true(file.exists(path))
  invisible(file.remove(path))
})

test_that("DcfHandler writes and reads back a DCF record", {
  path <- tempfile(fileext = ".dcf")
  h <- DcfHandler$new("dcf", path = path)
  h$process(wolf_entry(name = "n", message = "hello", type = "info"))
  m <- h$read()
  expect_true(is.matrix(m))
  expect_identical(unname(m[1, "message"]), "hello")
  invisible(file.remove(path))
})

test_that("ConnectionHandler requires a connection", {
  expect_error(ConnectionHandler$new("bad", connection = "not a connection"))
})

test_that("ConnectionHandler writes formatted entries to a connection", {
  path <- tempfile()
  con <- file(path, open = "w")
  h <- ConnectionHandler$new("conn", connection = con)
  h$process(wolf_entry(name = "n", message = "to con", type = "info"))
  h$close()
  expect_match(readLines(path, warn = FALSE), "to con", fixed = TRUE)
  invisible(file.remove(path))
})

test_that("StdoutHandler and StderrHandler bind to their streams", {
  expect_identical(StdoutHandler$new("o")$connection, stdout())
  expect_identical(StderrHandler$new("e")$connection, stderr())
})

test_that("add_handler() accepts character shorthand for built-in handlers", {
  w <- wolf("short", path = tempdir(), .default = FALSE)
  w$add_handler(stdout = "connection")
  expect_true("stdout" %in% names(w$handlers))
  expect_s3_class(w$handlers$stdout, "ConnectionHandler")
})

test_that("add_handler() errors on unnamed R6 generators", {
  w <- wolf("unnamed", path = tempdir(), .default = FALSE)
  expect_error(w$add_handler(StdoutHandler))
})

test_that("add_handler() removes duplicate names", {
  w <- wolf("dup", path = tempdir(), .default = FALSE)
  w$add_handler(e1 = StdoutHandler)
  w$add_handler(e1 = StderrHandler)
  expect_length(w$handlers, 1L)
  expect_identical(w$handlers$e1$connection, stderr())
})

test_that("remove_handler() drops a named handler", {
  w <- wolf("rm", path = tempdir(), .default = FALSE)
  w$add_handler(ConnectionHandler$new("x", connection = stdout()))
  w$remove_handler("x")
  expect_length(w$handlers, 0L)
})

test_that("handlers cannot be set directly", {
  w <- wolf("ro2", path = tempdir(), .default = FALSE)
  expect_error(w$handlers <- list(), "cannot set 'handlers' directly")
})

test_that("levels filter which entries reach handlers", {
  path <- tempfile(fileext = ".log")
  w <- wolf("filter", path = tempdir(), level = "warn", .default = FALSE)
  w$add_handler(LogHandler$new("f", path = path))
  w$info("skip me")
  w$warn("keep me")
  expect_length(readLines(path), 1L)
  expect_length(w$entries, 1L)
  invisible(file.remove(path))
})

test_that("level = 'none' records nothing", {
  w <- wolf("none", path = tempdir(), level = "none", .default = FALSE)
  w$error("ignored")
  expect_length(w$entries, 0L)
})

test_that("off() sets global to FALSE", {
  w <- wolf("off2", path = tempdir(), .default = FALSE)
  w$off()
  expect_false(w$global)
})

test_that("off() sets global to FALSE", {
  w <- wolf("off2", path = tempdir(), .default = FALSE)
  w$off()
  expect_false(w$global)
})

test_that("log() records messages as info entries", {
  w <- wolf("logexpr", path = tempdir(), .default = FALSE)
  res <- suppressMessages(w$log({
    message("note")
    42
  }))
  expect_identical(res, 42)
  expect_length(w$entries, 1L)
  expect_identical(as.character(w$entries[[1]]$type), "info")
})

test_that("log() records warnings with type 'warn'", {
  w <- wolf("logwarn", path = tempdir(), .default = FALSE)
  suppressWarnings(w$log(warning("careful")))
  expect_identical(as.character(w$entries[[1]]$type), "warn")
})
