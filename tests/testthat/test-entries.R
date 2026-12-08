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

test_that("wolf_entry() rejects invalid types", {
  expect_error(
    wolf_entry(name = "a", message = "x", type = "nope"),
    class = "fuj::match_arg_error"
  )
})

test_that("format.wolf_entry() partial method includes time, type, name, message", {
  t <- as.POSIXct("2026-01-02 03:04:05", tz = "UTC")
  e <- wolf_entry(name = "nm", message = "msg", time = t, type = "warn")
  out <- format(e, method = "partial")
  expect_match(out, "2026-01-02 03:04:05", fixed = TRUE)
  expect_match(out, "[warn]", fixed = TRUE)
  expect_match(out, "(nm)", fixed = TRUE)
  expect_match(out, "msg", fixed = TRUE)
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

test_that("Wolf level validates input and sets the active levels", {
  w <- wolf("lvl", path = tempdir(), .default = FALSE)
  expect_identical(w$level, "debug")
  w$level <- "warn"
  expect_identical(w$level, "warn")
  expect_error(w$level <- "loud", class = "fuj::match_arg_error")
})

test_that("Wolf handlers are read-only", {
  w <- wolf("ro", path = tempdir(), .default = FALSE)
  expect_error(w$handlers <- list())
})

test_that("Wolf entries are recorded in the logger", {
  w <- wolf("rec", path = tempdir(), .default = FALSE)
  w$info("hello")
  expect_length(w$entries, 1L)
  expect_s3_class(w$entries[[1]], "wolf_entry")
})
