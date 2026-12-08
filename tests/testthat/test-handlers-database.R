# basic ----

test_that("DbiHandler stores its connection and table", {
  skip_if_not_installed("RSQLite")
  skip_if_not_installed("DBI")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  h <- DbiHandler$new("db2", connection = con, table = "t")
  expect_identical(h$table, "t")
  expect_identical(h$connection, con)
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
