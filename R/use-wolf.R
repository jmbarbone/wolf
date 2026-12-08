#' Default wolf logger
#'
#' Environment holding the logger set by [use_wolf()].
#' @noRd
wolf_env <- new.env(parent = emptyenv())

# built-in handler types that can be referenced by name in a `.wolf` file
supported_handlers <- function() {
  c(
    "stdout",
    "stderr",
    "log",
    "csv",
    "csv2",
    "tsv",
    "tsv2",
    "dcf",
    "json",
    "jsonl",
    "yaml",
    "yaml12"
  )
}

#' Set up a default wolf logger from a directory
#'
#' Creates a [wolf()] logger from the `.wolf` configuration file in `path`.
#' If no `.wolf` file exists, a default one is written first. The logger is
#' stored as the default returned by [default_wolf()].
#'
#' The `.wolf` file is written in YAML.  All keys are optional:
#'
#' ```yaml
#' name: mypackage
#' path: logs
#' level: info
#' default: true
#' handlers:
#'   - stdout
#'   - name: run-log
#'     type: log
#'     path: run.log
#' ```
#'
#' * `name`: logger name; defaults to the basename of `path`
#' * `path`: directory for log files; relative paths resolve from the
#'   directory containing `.wolf`
#' * `level`: one of `"debug"`, `"info"`, `"warn"`, `"error"`, `"none"`
#' * `default`: whether to add the default log handler
#' * `handlers`: additional handlers; each is either a handler type name or a
#'   mapping with `type` (required), `name`, and arguments passed to the
#'   handler's constructor
#'
#' If `path` contains a `.vscode` directory, the `.vscode/settings.json` file
#' is updated to associate `.wolf` files with the package's JSON schema and
#' with the `yaml` language mode.
#'
#' Each location checked during setup is printed with one of
#' these actions:
#'
#' * `added`: created by this call
#' * `exists`: already present and left unchanged
#' * `replaced`: existed and was overwritten (log handlers overwrite by default)
#' * `updated`: existed and was modified
#' * `planned`: a log file that is created on the first log entry
#' * `skipped`: not checked or not changed, with the reason given
#'
#' @param path Directory to search for a `.wolf` file.
#' @returns The configured `Wolf` logger, invisibly.
#' @seealso [default_wolf()]
#' @examples
#' d <- tempfile()
#' dir.create(d)
#' writeLines(c("name: example", "level: info"), file.path(d, ".wolf"))
#' w <- use_wolf(d)
#' w$name
#' @export
use_wolf <- function(path = ".") {
  path <- normalizePath(path, winslash = "/", mustWork = TRUE)
  report <- new.env(parent = emptyenv())
  report$lines <- character()

  config_file <- file.path(path, ".wolf")
  if (file.exists(config_file)) {
    config <- read_wolf_config(config_file)
    add_step(report, "exists", config_file)
  } else {
    config <- list()
    write_default_wolf(config_file, basename(path))
    add_step(report, "added", config_file, "default configuration")
  }

  log_path <- normalizePath(
    resolve_path(config$path %||% ".", path),
    winslash = "/",
    mustWork = FALSE
  )
  if (dir.exists(log_path)) {
    add_step(report, "exists", log_path, "log directory")
  } else {
    dir.create(log_path, recursive = TRUE, showWarnings = FALSE)
    add_step(report, "added", log_path, "log directory")
  }

  name <- config$name %||% basename(path)
  w <- wolf(
    name = name,
    path = log_path,
    level = config$level %||% "debug",
    .default = isTRUE(config$default %||% TRUE)
  )
  if (isTRUE(config$default %||% TRUE)) {
    default_file <- file.path(log_path, sprintf(".wolf-%s.log", name))
    add_step(
      report,
      "planned",
      default_file,
      "default log, written on first entry"
    )
  }

  for (spec in config$handlers %||% list()) {
    w$add_handler(build_handler(spec, path, report))
  }

  vscode_dir <- file.path(path, ".vscode")
  if (dir.exists(vscode_dir)) {
    vscode <- update_vscode_schema(path)
    add_step(
      report,
      vscode$action,
      file.path(vscode_dir, "settings.json"),
      vscode$note
    )
    language <- update_vscode_language(path)
    add_step(
      report,
      language$action,
      file.path(vscode_dir, "settings.json"),
      language$note
    )
  } else {
    add_step(report, "skipped", vscode_dir, "no .vscode directory")
  }

  wolf_env$default <- w
  cat("use_wolf() setup:\n", paste0(report$lines, "\n"), sep = "")
  invisible(w)
}

#' Get the default wolf logger
#'
#' @returns The `Wolf` logger set by [use_wolf()], or `NULL` if none has been
#'   set in this session.
#' @seealso [use_wolf()]
#' @examples
#' default_wolf()
#' @export
default_wolf <- function() {
  wolf_env$default
}

# appends one formatted line to the setup report
add_step <- function(report, action, location, note = NULL) {
  suffix <- if (is.null(note)) "" else paste0(" (", note, ")")
  report$lines <- c(
    report$lines,
    sprintf("  %-9s %s%s", action, location, suffix)
  )
  invisible(report)
}

read_wolf_config <- function(file) {
  config <- yaml::read_yaml(file)
  if (is.null(config)) {
    return(list())
  }
  if (!is.list(config) || (length(config) > 0 && is.null(names(config)))) {
    stop(fuj::input_error("'.wolf' must be a YAML mapping"), call. = FALSE)
  }

  allowed <- c("name", "path", "level", "default", "handlers")
  unknown <- setdiff(names(config), allowed)
  if (length(unknown)) {
    stop(
      fuj::input_error(sprintf(
        "unknown key(s) in '.wolf': %s",
        paste(unknown, collapse = ", ")
      )),
      call. = FALSE
    )
  }

  config
}

write_default_wolf <- function(file, name) {
  writeLines(
    c(
      sprintf("name: %s", name),
      "path: \".\"",
      "level: debug",
      "default: true",
      "handlers: []"
    ),
    file
  )
  invisible(file)
}

build_handler <- function(spec, dir, report = NULL) {
  if (is.character(spec)) {
    spec <- list(type = spec)
  }

  type <- spec$type
  if (is.null(type) || !is.character(type) || length(type) != 1L) {
    stop(fuj::input_error("each handler must have a 'type'"), call. = FALSE)
  }
  if (!type %in% supported_handlers()) {
    stop(
      fuj::input_error(sprintf(
        "unknown handler type '%s'; expected one of: %s",
        type,
        paste(supported_handlers(), collapse = ", ")
      )),
      call. = FALSE
    )
  }

  args <- spec[setdiff(names(spec), c("type", "name"))]
  file_path <- NULL
  existed <- FALSE
  if (!is.null(args$path)) {
    file_path <- resolve_path(args$path, dir)
    existed <- file.exists(file_path)
    args$path <- file_path
  }

  class_name <- sprintf(
    "%sHandler",
    sub("(^[a-z])", "\\U\\1", type, perl = TRUE)
  )
  handler_class <- get(
    class_name,
    envir = asNamespace("wolf"),
    mode = "environment"
  )
  handler <- do.call(
    handler_class$new,
    c(list(name = spec$name %||% type), args)
  )

  if (!is.null(report)) {
    label <- sprintf("handler '%s'", spec$name %||% type)
    if (is.null(file_path)) {
      add_step(report, "added", label, type)
    } else if (!existed) {
      add_step(report, "added", file_path, label)
    } else {
      add_step(report, "replaced", file_path, label)
    }
  }

  handler
}

resolve_path <- function(p, dir) {
  if (grepl("^(/|~|[A-Za-z]:[/\\\\])", p)) {
    return(path.expand(p))
  }
  file.path(dir, p)
}

# returns a list with `action` and `note` for the report
update_vscode_schema <- function(path) {
  schema <- system.file("schema", "wolf.schema.json", package = "wolf")
  if (!nzchar(schema)) {
    return(list(action = "skipped", note = "wolf schema not installed"))
  }
  schema <- normalizePath(schema, winslash = "/", mustWork = TRUE)

  settings_file <- file.path(path, ".vscode", "settings.json")
  existed <- file.exists(settings_file)
  settings <- if (existed) read_vscode_settings(settings_file) else list()
  if (is.null(settings)) {
    return(list(action = "skipped", note = vscode_parse_note))
  }

  schemas <- settings[["yaml.schemas"]] %||% list()
  if (identical(schemas[[schema]], "**/.wolf")) {
    return(list(action = "exists", note = "wolf schema already configured"))
  }
  schemas[[schema]] <- "**/.wolf"
  settings[["yaml.schemas"]] <- schemas
  write_vscode_settings(settings, settings_file)

  if (existed) {
    list(action = "updated", note = "added wolf schema")
  } else {
    list(action = "added", note = "wolf schema")
  }
}

# returns a list with `action` and `note` for the report
update_vscode_language <- function(path) {
  settings_file <- file.path(path, ".vscode", "settings.json")
  existed <- file.exists(settings_file)
  settings <- if (existed) read_vscode_settings(settings_file) else list()
  if (is.null(settings)) {
    return(list(action = "skipped", note = vscode_parse_note))
  }

  associations <- settings[["files.associations"]] %||% list()
  if (identical(associations[["*.wolf"]], "yaml")) {
    return(list(action = "exists", note = "wolf language already configured"))
  }
  associations[["*.wolf"]] <- "yaml"
  settings[["files.associations"]] <- associations
  write_vscode_settings(settings, settings_file)

  if (existed) {
    list(action = "updated", note = "set *.wolf language to yaml")
  } else {
    list(action = "added", note = "set *.wolf language to yaml")
  }
}

vscode_parse_note <- "could not parse; comments are not supported in settings.json"

# returns NULL if the file cannot be parsed
read_vscode_settings <- function(file) {
  tryCatch(
    jsonlite::read_json(file, simplifyVector = FALSE),
    error = function(e) NULL
  )
}

write_vscode_settings <- function(settings, file) {
  jsonlite::write_json(settings, file, auto_unbox = TRUE, pretty = TRUE)
  invisible(file)
}
