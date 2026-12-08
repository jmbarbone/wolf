# basic ----

test_that("TableHandler writes a header and one row per entry", {
  path <- withr::local_tempfile(fileext = ".txt")
  h <- TableHandler$new("tbl", path = path)
  h$process(wolf_entry(name = "n", message = "one", type = "info"))
  h$process(wolf_entry(name = "n", message = "two", type = "warn"))
  lines <- readLines(path)
  expect_length(lines, 3L)
  expect_match(lines[[1]], "time type name message", fixed = TRUE)
})

test_that("CsvHandler writes comma-separated output readable by read()", {
  path <- withr::local_tempfile(fileext = ".csv")
  h <- CsvHandler$new("csv", path = path)
  h$process(wolf_entry(name = "n", message = "hi, there", type = "info"))
  df <- h$read()
  expect_identical(nrow(df), 1L)
  expect_identical(df$message, "hi, there")
})

test_that("TsvHandler and Tsv2Handler use tab and pipe separators", {
  p1 <- withr::local_tempfile(fileext = ".tsv")
  p2 <- withr::local_tempfile(fileext = ".tsv2")
  TsvHandler$new("tsv", path = p1)$process(
    wolf_entry(name = "n", message = "m", type = "info")
  )
  Tsv2Handler$new("tsv2", path = p2)$process(
    wolf_entry(name = "n", message = "m", type = "info")
  )
  expect_match(readLines(p1)[[1]], "\t", fixed = TRUE)
  expect_match(readLines(p2)[[1]], "|", fixed = TRUE)
})

test_that("modify_opts() merges valid options", {
  opts <- modify_opts(sep = ";", dec = ",")
  expect_identical(opts$sep, ";")
  expect_identical(opts$dec, ",")
})

# errors and warnings ----

test_that("modify_opts() rejects unknown options", {
  expect_error(modify_opts(not_an_option = 1), class = "value_error")
})
