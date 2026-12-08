# basic ----

test_that("JsonlHandler writes one JSON object per line and reads them back", {
  skip_if_not_installed("jsonlite")
  path <- withr::local_tempfile(fileext = ".jsonl")
  h <- JsonlHandler$new("jsonl", path = path)
  h$process(wolf_entry(name = "n", message = "a", type = "info"))
  h$process(wolf_entry(name = "n", message = "b", type = "error"))
  expect_length(readLines(path), 2L)
  parsed <- h$read()
  expect_length(parsed, 2L)
  expect_identical(parsed[[2]]$type, "error")
})

test_that("JsonHandler saves all entries on close", {
  skip_if_not_installed("jsonlite")
  path <- withr::local_tempfile(fileext = ".json")
  h <- JsonHandler$new("json", path = path)
  h$process(wolf_entry(name = "n", message = "a", type = "info"))
  h$process(wolf_entry(name = "n", message = "b", type = "error"))
  h$close()
  parsed <- h$read()
  expect_identical(nrow(parsed), 2L)
  expect_identical(parsed$message, c("a", "b"))
  expect_identical(parsed$type, c("info", "error"))
})

test_that("JsonlHandler read() returns NULL for a missing file", {
  skip_if_not_installed("jsonlite")
  h <- JsonlHandler$new("missing", path = tempfile(fileext = ".jsonl"))
  expect_null(h$read())
})
