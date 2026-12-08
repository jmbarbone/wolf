# basic ----

test_that("wolf_entry() creates a classed object with an id", {
  e <- wolf_entry(name = "test", message = "hello", type = "info")
  expect_s3_class(e, "wolf_entry")
  expect_s3_class(e$type, "ordered")
  expect_identical(as.character(e$type), "info")
  expect_identical(e$name, "test")
  expect_identical(e$message, "hello")
  expect_type(e$id, "character")
})

test_that("wolf_entry() id depends on content", {
  t <- as.POSIXct("2026-01-01 00:00:00", tz = "UTC")
  e1 <- wolf_entry(name = "a", message = "x", time = t, type = "debug")
  e2 <- wolf_entry(name = "a", message = "y", time = t, type = "debug")
  expect_false(identical(e1$id, e2$id))
})

test_that("wolf_entry() id is stable for identical inputs", {
  t <- as.POSIXct("2026-01-01 00:00:00", tz = "UTC")
  e1 <- wolf_entry(name = "a", message = "x", time = t, type = "info")
  e2 <- wolf_entry(name = "a", message = "x", time = t, type = "info")
  expect_identical(e1$id, e2$id)
})

test_that("wolf_entry() id differs when only the message differs", {
  t <- as.POSIXct("2026-01-01 00:00:00", tz = "UTC")
  e1 <- wolf_entry(name = "a", message = "x", time = t, type = "info")
  e2 <- wolf_entry(name = "a", message = "z", time = t, type = "info")
  expect_false(identical(e1$id, e2$id))
})

test_that("wolf_entry() id does not depend on frame", {
  t <- as.POSIXct("2026-01-01 00:00:00", tz = "UTC")
  e1 <- wolf_entry(name = "a", message = "x", time = t, frame = new.env())
  e2 <- wolf_entry(name = "a", message = "x", time = t, frame = new.env())
  expect_identical(e1$id, e2$id)
})

test_that("wolf_entry() ids differ across types", {
  t <- as.POSIXct("2026-01-01", tz = "UTC")
  a <- wolf_entry(name = "a", message = "m", time = t, type = "info")
  b <- wolf_entry(name = "a", message = "m", time = t, type = "warn")
  expect_false(identical(a$id, b$id))
})

test_that("wolf_entry() stores the expression", {
  e <- wolf_entry(name = "n", message = "m", type = "warn", expr = quote(x))
  expect_identical(format(e$expr), "x")
})

# nolint next: line_length_linter.
test_that("format.wolf_entry() partial method includes time, type, name, message", {
  t <- as.POSIXct("2026-01-02 03:04:05", tz = "UTC")
  e <- wolf_entry(name = "nm", message = "msg", time = t, type = "warn")
  out <- format(e, method = "partial")
  expect_match(out, "2026-01-02 03:04:05", fixed = TRUE)
  expect_match(out, "[warn]", fixed = TRUE)
  expect_match(out, "(nm)", fixed = TRUE)
  expect_match(out, "msg", fixed = TRUE)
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

test_that("print.wolf_entry() runs for default and compact methods", {
  e <- wolf_entry(name = "nm", message = "msg", type = "info")
  expect_output(print(e), "nm")
  expect_output(print(e, method = "compact"), "msg")
})

test_that("as.list.wolf_entry() returns plain character fields", {
  e <- wolf_entry(name = "nm", message = c("a", "b"), type = "error")
  l <- as.list(e)
  expect_identical(l$message, "a b")
  expect_identical(l$name, "nm")
  expect_identical(l$condition, "")
})

test_that("as.data.frame.wolf_entry() returns a one-row data frame", {
  e <- wolf_entry(name = "nm", message = "msg", type = "info")
  df <- as.data.frame(e)
  expect_s3_class(df, "data.frame")
  expect_identical(nrow(df), 1L)
  expect_true(all(c("time", "type", "name", "message") %in% names(df)))
})

# errors and warnings ----

test_that("wolf_entry() rejects invalid types", {
  expect_error(
    wolf_entry(name = "a", message = "x", type = "nope"),
    class = "fuj::match_arg_error"
  )
})
