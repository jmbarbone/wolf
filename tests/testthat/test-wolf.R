# basic ----

test_that("wolf() constructor forwards name, path, and level", {
  w <- wolf("ctor", path = tempdir(), level = "info", .default = FALSE)
  expect_identical(w$name, "ctor")
  expect_identical(w$path, tempdir())
  expect_identical(w$level, "info")
})

test_that("Wolf level defaults to debug and can be set", {
  w <- wolf("lvl", path = tempdir(), .default = FALSE)
  expect_identical(w$level, "debug")
  w$level <- "warn"
  expect_identical(w$level, "warn")
})

test_that("wolf() adds the default handler when .default = TRUE", {
  w <- wolf("def", path = tempdir(), .default = TRUE)
  expect_length(w$handlers, 1L)
  expect_identical(names(w$handlers), "default")
})

test_that("Wolf entries are recorded in the logger", {
  w <- wolf("rec", path = tempdir(), .default = FALSE)
  w$info("hello")
  expect_length(w$entries, 1L)
  expect_s3_class(w$entries[[1]], "wolf_entry")
})

test_that("add_handler() accepts character shorthand for built-in handlers", {
  w <- wolf("short", path = tempdir(), .default = FALSE)
  w$add_handler(stdout = "connection")
  expect_true("stdout" %in% names(w$handlers))
  expect_s3_class(w$handlers$stdout, "ConnectionHandler")
})

test_that("remove_handler() drops a named handler", {
  w <- wolf("rm", path = tempdir(), .default = FALSE)
  w$add_handler(ConnectionHandler$new("x", connection = stdout()))
  w$remove_handler("x")
  expect_length(w$handlers, 0L)
})

test_that("level = 'none' records nothing", {
  w <- wolf("none", path = tempdir(), level = "none", .default = FALSE)
  w$error("ignored")
  expect_length(w$entries, 0L)
})

test_that("debug() and info() record entries at their levels", {
  w <- wolf("lvls", path = tempdir(), level = "debug", .default = FALSE)
  w$debug("d")
  w$info("i")
  types <- vapply(w$entries, function(e) as.character(e$type), character(1))
  expect_identical(types, c("debug", "info"))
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

# errors and warnings ----

test_that("log() records warnings with type 'warn'", {
  w <- wolf("logwarn", path = tempdir(), .default = FALSE)
  suppressWarnings(w$log(warning("careful")))
  expect_identical(as.character(w$entries[[1]]$type), "warn")
})

test_that("level setter validates against allowed values", {
  w <- wolf("lv", path = tempdir(), .default = FALSE)
  expect_error(w$level <- "trace", class = "fuj::match_arg_error")
  expect_error(w$level <- "loud", class = "fuj::match_arg_error")
})

test_that("handlers cannot be set directly", {
  w <- wolf("ro2", path = tempdir(), .default = FALSE)
  expect_error(w$handlers <- list(), "cannot set 'handlers' directly")
})

test_that("add_handler() errors on unnamed R6 generators", {
  w <- wolf("unnamed", path = tempdir(), .default = FALSE)
  expect_error(w$add_handler(StdoutHandler), class = "input_error")
})

test_that("add_handler() rejects unknown built-in shorthand names", {
  w <- wolf("unk", path = tempdir(), .default = FALSE)
  expect_error(w$add_handler(nope = "does_not_exist"))
})

test_that("remove_handler() errors when name is missing", {
  w <- wolf("miss", path = tempdir(), .default = FALSE)
  expect_error(w$remove_handler("nothing"), "no handler with that name")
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

# advanced ----

test_that("add_handler() removes duplicate names", {
  w <- wolf("dup", path = tempdir(), .default = FALSE)
  w$add_handler(e1 = StdoutHandler)
  w$add_handler(e1 = StderrHandler)
  expect_length(w$handlers, 1L)
  expect_identical(w$handlers$e1$connection, stderr())
})

test_that("levels filter which entries reach handlers", {
  path <- withr::local_tempfile(fileext = ".log")
  w <- wolf("filter", path = tempdir(), level = "warn", .default = FALSE)
  w$add_handler(LogHandler$new("f", path = path))
  w$info("skip me")
  w$warn("keep me")
  expect_length(readLines(path), 1L)
  expect_length(w$entries, 1L)
})

test_that("wolf() works end to end", {
  w <- wolf("test-wolf", .default = FALSE)
  my_handler <- LogHandler$new("e1", path = tempfile(fileext = ".log"))
  w$add_handler(my_handler)
  # ensure that logging is written to the stdout()
  w$add_handler(ConnectionHandler$new("e2"))
  w$log(message("this"))
  w$debug("debugging info")
  expect_true(file.exists(my_handler$path))
  expect_length(readLines(my_handler$path), 2)
  invisible(file.remove(my_handler$path))
})
