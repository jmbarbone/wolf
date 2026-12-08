report <- function(expr) {
  testthat::capture_output(expr)
}

test_that("use_wolf() creates a default .wolf file when none exists", {
  d <- withr::local_tempdir()
  msgs <- report(use_wolf(d))
  expect_true(file.exists(file.path(d, ".wolf")))
  expect_match(msgs, "added\\s+.*\\.wolf \\(default configuration\\)")
  expect_match(msgs, "planned\\s+.*\\.wolf-.*\\.log")
  expect_match(msgs, "skipped\\s+.*\\.vscode \\(no .vscode directory\\)")
  cfg <- yaml::read_yaml(file.path(d, ".wolf"))
  expect_identical(cfg$level, "debug")
  expect_true(cfg$default)
  expect_identical(cfg$name, basename(normalizePath(d, winslash = "/")))
})

test_that("use_wolf() reports an existing .wolf file as exists and does not overwrite it", {
  d <- withr::local_tempdir()
  writeLines("level: warn", file.path(d, ".wolf"))
  msgs <- report(use_wolf(d))
  expect_match(msgs, "exists\\s+.*\\.wolf")
  expect_no_match(msgs, "added\\s+.*\\.wolf \\(default")
  expect_identical(readLines(file.path(d, ".wolf")), "level: warn")
})

test_that("use_wolf() reports the log directory as added, then exists", {
  d <- withr::local_tempdir()
  writeLines("path: out/logs", file.path(d, ".wolf"))
  first <- report(use_wolf(d))
  expect_match(first, "added\\s+.*out/logs \\(log directory\\)")
  expect_true(dir.exists(file.path(d, "out", "logs")))
  second <- report(use_wolf(d))
  expect_match(second, "exists\\s+.*out/logs \\(log directory\\)")
})

test_that("use_wolf() reports the .vscode schema as added, then exists", {
  d <- withr::local_tempdir()
  dir.create(file.path(d, ".vscode"))
  first <- report(use_wolf(d))
  expect_match(first, "added\\s+.*settings\\.json")
  second <- report(use_wolf(d))
  expect_match(second, "exists\\s+.*settings\\.json \\(wolf schema already")
})

test_that("use_wolf() sets the .wolf file association to yaml, then exists", {
  d <- withr::local_tempdir()
  dir.create(file.path(d, ".vscode"))
  first <- report(use_wolf(d))
  expect_match(first, "updated\\s+.*settings\\.json \\(set \\*\\.wolf language")
  settings <- jsonlite::read_json(file.path(d, ".vscode", "settings.json"))
  expect_identical(settings[["files.associations"]][["*.wolf"]], "yaml")
  second <- report(use_wolf(d))
  expect_match(second, "exists\\s+.*settings\\.json \\(wolf language already")
})

test_that("use_wolf() reports an existing settings.json as updated", {
  d <- withr::local_tempdir()
  dir.create(file.path(d, ".vscode"))
  writeLines("{}", file.path(d, ".vscode", "settings.json"))
  msgs <- report(use_wolf(d))
  expect_match(msgs, "updated\\s+.*settings\\.json")
})

test_that("use_wolf() reports unparseable settings.json as skipped", {
  d <- withr::local_tempdir()
  dir.create(file.path(d, ".vscode"))
  writeLines("{ \"a\": ", file.path(d, ".vscode", "settings.json"))
  msgs <- report(use_wolf(d))
  expect_match(msgs, "skipped\\s+.*settings\\.json")
})

test_that("use_wolf() reports a log handler file as added, then replaced", {
  d <- withr::local_tempdir()
  writeLines(
    c(
      "default: false",
      "handlers:",
      "  - name: r",
      "    type: log",
      "    path: r.log"
    ),
    file.path(d, ".wolf")
  )
  first <- report(use_wolf(d))
  expect_match(first, "added\\s+.*r\\.log \\(handler 'r'\\)")
  writeLines("old", file.path(d, "r.log"))
  second <- report(use_wolf(d))
  expect_match(second, "replaced\\s+.*r\\.log \\(handler 'r'\\)")
})

test_that("use_wolf() messages are reported for every step", {
  d <- withr::local_tempdir()
  msgs <- report(use_wolf(d))
  expect_match(msgs, "use_wolf\\(\\) setup:")
})
