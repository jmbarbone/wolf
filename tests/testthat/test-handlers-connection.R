# basic ----

test_that("ConnectionHandler writes formatted entries to a connection", {
  path <- withr::local_tempfile()
  con <- file(path, open = "w")
  h <- ConnectionHandler$new("conn", connection = con)
  h$process(wolf_entry(name = "n", message = "to con", type = "info"))
  h$close()
  expect_match(readLines(path, warn = FALSE), "to con", fixed = TRUE)
})

test_that("StdoutHandler and StderrHandler bind to their streams", {
  expect_identical(StdoutHandler$new("o")$connection, stdout())
  expect_identical(StderrHandler$new("e")$connection, stderr())
})

# errors and warnings ----

test_that("ConnectionHandler requires a connection", {
  expect_error(
    ConnectionHandler$new("bad", connection = "not a connection"),
    class = "class_error"
  )
})
