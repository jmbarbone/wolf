# basic ----

test_that("handler names are stored", {
  h <- LogHandler$new("named", path = withr::local_tempfile())
  expect_identical(h$name, "named")
})

test_that("inactive handlers ignore entries", {
  path <- withr::local_tempfile(fileext = ".log")
  h <- LogHandler$new("off", path = path)
  h$active <- FALSE
  h$process(wolf_entry(name = "n", message = "x", type = "info"))
  expect_length(h$entries, 0L)
  expect_false(file.exists(path))
})

test_that("handler entries are tracked when processed", {
  path <- tempfile(fileext = ".log")
  h <- FileHandler$new("ent", path = path)
  h$process(wolf_entry(name = "n", message = "one", type = "info"))
  expect_length(h$entries, 1L)
  expect_length(h$read(), 1L)
  invisible(file.remove(path))
})

# advanced ----

test_that("delayed handlers queue entries until closed", {
  path <- withr::local_tempfile(fileext = ".log")
  h <- LogHandler$new("delay", path = path, delay = TRUE)
  h$process(wolf_entry(name = "n", message = "a", type = "info"))
  h$process(wolf_entry(name = "n", message = "b", type = "info"))
  expect_length(h$queued, 2L)
  expect_false(file.exists(path))
  h$close()
  expect_length(readLines(path), 2L)
  expect_length(h$queued, 0L)
})

test_that("inactive handlers do not write on close", {
  path <- tempfile(fileext = ".log")
  h <- LogHandler$new("ia", path = path, delay = TRUE)
  h$process(wolf_entry(name = "n", message = "x", type = "info"))
  h$active <- FALSE
  h$close()
  expect_false(file.exists(path))
})
