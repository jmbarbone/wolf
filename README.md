
<!-- README.md is generated from README.Rmd. Please edit that file -->

# wolf

<!-- badges: start -->

[![R-CMD-check](https://github.com/jmbarbone/wolf/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/jmbarbone/wolf/actions/workflows/R-CMD-check.yaml)
<!-- badges: end -->

The goal of wolf is to generate simple and flexible logging for **R**.

## Installation

You can install the development version of wolf like so:

``` r
pak::pak("github::jmbarbone/wolf")
```

## Example

You can create a new logging object with a call to `wolf()`. The `Wolf`
class contains methods for including built-in handlers.

Simple insert you logging message into the method.

The `"stdout"` handler ensures that all log messages are printed to the
console.

``` r
library(wolf)
w <- wolf("readme")
w$add_handler("stdout")
w$info("Hello, wolf!")
#> 2026-12-08 00:13:02 [info] (readme) Hello, wolf!
w$debug("This is a debug message.")
#> 2026-12-08 00:13:02 [debug] (readme) This is a debug message.
```

The `Wolf` class also has a `$log()` method, which accepts an expression
and picks up on conditions that are signaled.

The **message** below is still printed, but we’ve also stored the
message in the signalled condition.

``` r
hello <- function() {
  message("I'm inside a function")
  NULL
}

w$log(hello())
#> 2026-12-08 00:13:02 [info] (readme) I'm inside a function
#> I'm inside a function
#> NULL
# NOTE: try() doesn't signal a condition
try(w$log(df$column))
#> 2026-12-08 00:13:02 [error] (readme) object of type 'closure' is not subsettableError in df$column : object of type 'closure' is not subsettable
```

## Project configuration with `.wolf`

`use_wolf()` builds a logger from a `.wolf` YAML file in a project
directory and stores it as the default logger, which `default_wolf()`
returns.

``` r
proj <- tempfile("myproject")
dir.create(proj)
writeLines(
  c(
    "name: myproject",
    "path: logs",
    "level: info",
    "handlers:",
    "  - stdout",
    "  - name: run",
    "    type: log",
    "    path: run.log"
  ),
  file.path(proj, ".wolf")
)
```

Calling `use_wolf()` in that directory creates the logger, and
`default_wolf()` returns it from anywhere in the session. It prints a
setup report with one line per location it checked: `added`, `exists`,
`replaced`, `updated`, `planned` (a log file created on the first
entry), or `skipped`, each with a reason.

``` r
use_wolf(proj)
#> use_wolf() setup:
#>   exists    /tmp/pa-1000/32683278-f535-40a2-9609-e15b3fc85a9b/RtmpHElRt3/myprojectbdac547406e2/.wolf
#>   added     /tmp/pa-1000/32683278-f535-40a2-9609-e15b3fc85a9b/RtmpHElRt3/myprojectbdac547406e2/logs (log directory)
#>   planned   /tmp/pa-1000/32683278-f535-40a2-9609-e15b3fc85a9b/RtmpHElRt3/myprojectbdac547406e2/logs/.wolf-myproject.log (default log, written on first entry)
#>   added     handler 'stdout' (stdout)
#>   added     /tmp/pa-1000/32683278-f535-40a2-9609-e15b3fc85a9b/RtmpHElRt3/myprojectbdac547406e2/run.log (handler 'run')
#>   skipped   /tmp/pa-1000/32683278-f535-40a2-9609-e15b3fc85a9b/RtmpHElRt3/myprojectbdac547406e2/.vscode (no .vscode directory)
default_wolf()$name
#> [1] "myproject"
default_wolf()$level
#> [1] "info"

default_wolf()$info("Logged with the default logger")
#> 2026-12-08 00:13:02 [info] (myproject) Logged with the default logger
default_wolf()$debug("Below the 'info' level, so not recorded")
```

Packages can call `default_wolf()` at run time to log to the project’s
logger.

If no `.wolf` file exists, `use_wolf()` writes a default one and reports
it as `added`.

``` r
empty <- tempfile("emptyproject")
dir.create(empty)
use_wolf(empty)
#> use_wolf() setup:
#>   added     /tmp/pa-1000/32683278-f535-40a2-9609-e15b3fc85a9b/RtmpHElRt3/emptyprojectbdac43ecb75a/.wolf (default configuration)
#>   exists    /tmp/pa-1000/32683278-f535-40a2-9609-e15b3fc85a9b/RtmpHElRt3/emptyprojectbdac43ecb75a (log directory)
#>   planned   /tmp/pa-1000/32683278-f535-40a2-9609-e15b3fc85a9b/RtmpHElRt3/emptyprojectbdac43ecb75a/.wolf-emptyprojectbdac43ecb75a.log (default log, written on first entry)
#>   skipped   /tmp/pa-1000/32683278-f535-40a2-9609-e15b3fc85a9b/RtmpHElRt3/emptyprojectbdac43ecb75a/.vscode (no .vscode directory)
```

``` r
run_job <- function() {
  default_wolf()$info("job started")
  invisible(TRUE)
}
run_job()
```

## Other logging packages

…
