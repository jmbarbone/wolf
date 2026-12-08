# Example of a custom handler, for DuckDB

require(wolf)
library(R6)
library(duckdb)

if (fuj::available_namespace("tibble")) {
  tibble <- tibble::as_tibble
} else {
  tibble <- as.data.frame
}

DuckDbHandler <- R6Class(
  "DuckDbHandler",
  inherit = WolfHandler,
  public = list(
    connection = NULL,
    table = NULL,
    initialize = function(name, connection, table, ...) {
      if (!inherits(connection, "duckdb_connection")) {
        stop(fuj::class_error(
          "'connection' must be a duckdb_connection object"
        ))
      }
      super$initialize(name, ...) # very highly recommended
      self$connection <- connection
      self$table <- table
    },
    init_writer = function() {
      DBI::dbSendQuery(
        self$connection,
        sprintf(
          "CREATE TABLE IF NOT EXISTS %s (
            time TIMESTAMP,
            type STRING,
            name STRING,
            message STRING,
            frame STRING,
            expr STRING,
            condition STRING,
            id STRING
          )",
          self$table
        )
      )
    },
    single_writer = function(entry) {
      df <- as.data.frame(entry)
      DBI::dbWriteTable(self$connection, self$table, df, append = TRUE)
    },
    bulk_writer = function(entries) {
      df <- do.call(rbind, lapply(entries, as.data.frame))
      DBI::dbWriteTable(self$connection, self$table, df, append = TRUE)
    },
    read = function() {
      df <- DBI::dbReadTable(self$connection, self$table)
      df$type <- ordered(df$type, c("debug", "info", "warn", "error"))
      df$expr <- lapply(df$expr, \(e) if (!is.null(e)) str2expression(e))
      tibble(df)
    }
  )
)

# ":memory:"
con <- DBI::dbConnect(duckdb(), dbdir = ":memory:")
duck_db_handler <- DuckDbHandler$new("duckdb", con, "wolf")

w <- wolf()
w$add_handler(duck_db_handler)
w$info("This is an info message")
w$warn("This is a warning message")

print(duck_db_handler$read())

# now with just the database handler

dbi_con <- DBI::dbConnect(duckdb(), dbdir = ":memory:")
duck_handler <- DbiHandler$new(
  "duckdb",
  connection = dbi_con,
  table = "wolf",
  delay = TRUE
)
duck_handler$delay <- TRUE
w <- wolf()
w$add_handler(duck_handler)
w$info("This is a message")
DBI::dbReadTable(dbi_con, "wolf")
duck_handler$delay <- FALSE
w$info("This is another message")
DBI::dbReadTable(dbi_con, "wolf")
