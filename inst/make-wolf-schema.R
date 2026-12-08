# Generates inst/schema/wolf.schema.json, the JSON schema for `.wolf` files.
# Run from the package root:
#   source("inst/make-wolf-schema.R"); make_wolf_schema()

#' Create the JSON schema for `.wolf` files
#'
#' @param handlers Character vector of handler type names accepted as strings
#'   or as `type` values in a handler mapping.
#' @param file Path to write the schema to.  `NULL` returns the JSON string.
#' @returns The schema as a JSON string, invisibly if `file` is given.
make_wolf_schema <- function(
  handlers = c(
    "stdout", "stderr", "log", "csv", "csv2", "tsv", "tsv2", "dcf", "json",
    "jsonl", "yaml", "yaml12"
  ),
  file = "inst/schema/wolf.schema.json"
) {
  levels <- c("debug", "info", "warn", "error", "none")
  handler_type <- list(type = "string", enum = as.list(handlers))
  handler_object <- list(
    type = "object",
    description = "A handler with arguments passed to its constructor.",
    properties = list(
      type = handler_type,
      name = list(type = "string", description = "Handler name."),
      path = list(type = "string", description = "File path for the handler.")
    ),
    required = list("type"),
    additionalProperties = TRUE
  )

  schema <- list(
    `$schema` = "https://json-schema.org/draft/2020-12/schema",
    `$id` = "https://github.com/jmbarbone/wolf/inst/schema/wolf.schema.json",
    title = "wolf configuration",
    description = "Configuration for wolf::use_wolf(), stored in a .wolf file.",
    type = "object",
    properties = list(
      name = list(type = "string", description = "Logger name."),
      path = list(
        type = "string",
        description = "Log directory; relative paths resolve from the .wolf file."
      ),
      level = list(
        type = "string",
        enum = as.list(levels),
        description = "Logging level."
      ),
      default = list(
        type = "boolean",
        description = "Whether to add the default log handler."
      ),
      handlers = list(
        type = "array",
        description = "Additional handlers.",
        items = list(
          anyOf = list(
            list(type = "string", enum = as.list(handlers)),
            handler_object
          )
        )
      )
    ),
    additionalProperties = FALSE
  )

  json <- jsonlite::toJSON(schema, auto_unbox = TRUE, pretty = TRUE)
  if (is.null(file)) {
    return(json)
  }
  dir.create(dirname(file), showWarnings = FALSE, recursive = TRUE)
  writeLines(json, file)
  invisible(json)
}

