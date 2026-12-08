# basic ----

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
