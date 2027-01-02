## =====================================================================
##  How precise are the results of a group, and how many datasets do they need?
##  A step of the line: load_scheduler.R starts it after save. The group's
##  target says so: here it gets the results, and its answer is checked. This is
##  the only step that reads saved results. Only track decides what happens then
## =====================================================================

## Measures what track asked for, from what is saved. Gives per group what was
## asked, and in `now` what measure() gives, or its error
measure_tasks <- function(run) {
  lapply(run$to_measure, function(asked) {
    tasks <- lapply(run$tasks[asked$ids], in_this_round)
    c(asked, list(now = tryCatch(measure(run, tasks), error = identity)))
  })
}

## All rounds that are saved already, before anything runs. Several can be, so
## track and measure take turns until nothing is left to measure
measure_saved <- function(run) {
  track_tasks(run, changed = names(run$groups))
  while (length(run$to_measure) > 0) {
    # apart: track empties `to_measure` first
    measured <- measure_tasks(run)
    track_tasks(run, measured = measured)
  }
}

## How precise a group is now: list(precision, target, needed). With methods each
## is measured by itself, and the least precise one decides
measure <- function(run, tasks) {
  each <- lapply(unname(tasks), function(task) measure_one(run, task))
  each <- do.call(rbind, each)
  least_precise(each, each$needed)
}

## One task: a table with the precision, the target and the datasets needed of
## each of its quantities. Only from what the study put in `measured`, and what
## the plan says of the task: its name, method and arguments
measure_one <- function(run, task) {
  chosen <- task$target
  name <- task$row$precision_measure
  target <- as.numeric(task$row$target)
  batches <- read_batches(task$folder)
  # also a table when there are no results
  results <- dplyr::bind_rows(results_of_task(task, run$tasks, batches))
  measured <- unique(unlist(lapply(unname(batches), `[[`, "measured")))
  arguments <- sub("^arg_", "", grep("^arg_", names(task$row), value = TRUE))
  gets <- intersect(
    names(results),
    c("setting", "method", "dataset", arguments, measured)
  )
  rule <- chosen$measure
  seed <- seed_stopping(run$seed, task)
  now <- if (chosen$own) {
    with_only_measured(rule, setdiff(names(results), gets), {
      given <- list(only_measured(results[gets]))
      if ("target" %in% names(formals(args(rule)))) {
        given$target <- target
      }
      from_seed(seed, do.call(rule, given))
    })
  } else {
    rule(results[gets], measured)
  }
  now <- as_precision(now, target, name)
  datasets <- length(unique(results$dataset))
  now$needed <- from_seed(seed, needed_for(now, datasets, chosen$needed))
  now
}


## ---- A target function gets only `measured` ---------------------------------

## R gives NULL for a column that is not there, and dplyr takes another object
## with that name. The precision would then be wrong without anyone knowing, so
## both are an error here.

## The results as a data frame of which a missing column is an error with $, [[
## ]] and [ ]
only_measured <- function(results) {
  class(results) <- c("only_measured", class(results))
  results
}

#' @export
`$.only_measured` <- function(x, name) x[[name]]

#' @export
`[[.only_measured` <- function(x, i, ...) {
  if (...length() == 0) {
    stop_without_column(x, i)
  }
  NextMethod()
}

#' @export
`[.only_measured` <- function(x, i, j, ...) {
  # x[columns], or x[rows, columns]
  if (nargs() - ...length() == 2) {
    if (!missing(i)) stop_without_column(x, i)
  } else if (!missing(j)) {
    stop_without_column(x, j)
  }
  NextMethod()
}

stop_without_column <- function(x, columns) {
  if (is.character(columns) && !all(columns %in% names(x))) {
    cli::cli_abort(
      "the results have no column {.code {setdiff(columns, names(x))[1]}}"
    )
  }
}

## Runs `code`, which calls the target function `own`. An error says what to do
## when it may come from a column of `left_out`
with_only_measured <- function(own, left_out, code) {
  used <- intersect(names_used(own), left_out)
  elsewhere <- Filter(
    function(name) {
      !is.function(get0(name, environment(own), ifnotfound = identity))
    },
    used
  )
  if (length(elsewhere) > 0) {
    cli::cli_abort(
      "the study also has an object {.code {elsewhere[1]}}, which would be used instead of the column. Give one of them another name. {only_these_columns(elsewhere)}"
    )
  }
  tryCatch(
    withCallingHandlers(code, warning = function(w) {
      # a tibble only warns
      said <- condition_text(w)
      if (
        startsWith(said, "Unknown or uninitialised column") &&
          any(words(said) %in% left_out)
      ) {
        cli::cli_abort("{said}")
      }
    }),
    error = function(e) {
      said <- condition_text(e)
      columns <- union(intersect(left_out, words(said)), used)
      if (length(columns) > 0) {
        said <- gsub("\\s*\n\\s*", " ", said)
        said <- paste0(only_these_columns(columns), ". R says: ", said)
      }
      cli::cli_abort("{said}")
    }
  )
}

only_these_columns <- function(columns) {
  columns <- paste0("`", columns, "`", collapse = ", ")
  paste0(
    "A target function gets only the columns of `measured`, `setting`, `method`, `dataset` and the ",
    "arguments, so not ",
    columns,
    ". If the precision needs it, change the study: put it in `measured`"
  )
}

words <- function(text) {
  sub("[.]+$", "", unlist(regmatches(text, gregexpr("[[:alnum:]_.]+", text))))
}

## The names of variables that a function of the study uses and does not make
## itself, also in the study's other functions that it calls
names_used <- function(fn) {
  home <- environment(fn)
  variables <- character()
  seen <- character()
  to_do <- list(fn)
  while (length(to_do) > 0) {
    found <- codetools::findGlobals(to_do[[1]], merge = FALSE)
    variables <- union(variables, found$variables)
    new <- setdiff(unlist(found), seen)
    seen <- c(seen, new)
    helpers <- Filter(
      function(helper) is.function(helper) && !is.primitive(helper),
      mget(new, home, ifnotfound = list(NULL))
    )
    to_do <- c(to_do[-1], unname(helpers))
  }
  variables
}


## ---- What it needs ----------------------------------------------------------

## What a measure gave, as a data frame with a row per quantity: its
## precision (such as an MCSE) and its target
as_precision <- function(now, target, name) {
  if (is.data.frame(now)) {
    if ("needed" %in% names(now)) {
      cli::cli_abort(
        "{name}() gives a column `needed`, which is not used. Leave it out, or calculate it in `needed` of create_measure()"
      )
    }
    now <- list(precision = now[["precision"]], target = now[["target"]])
  } else {
    now <- list(precision = now)
  }
  now$target <- now$target %||% target
  usable <- function(x) {
    is.numeric(x) && length(x) > 0 && all(is.finite(x))
  }
  if (!usable(now$precision) || !usable(now$target) || any(now$target <= 0)) {
    cli::cli_abort("{name}() gave no usable precision")
  }
  data.frame(
    precision = as.vector(now$precision),
    target = as.vector(now$target)
  )
}

## How many datasets each quantity needs in all. `needed`: the function
## of the measure. One by one, so it need not work for several at once
needed_for <- function(now, datasets, needed) {
  each <- Map(
    function(precision, target) needed(precision, target, datasets),
    now$precision,
    now$target
  )
  usable <- vapply(
    each,
    function(x) is.numeric(x) && length(x) == 1 && is.finite(x),
    NA
  )
  if (!all(usable)) {
    cli::cli_abort("`needed` of the measure gave no usable number of datasets")
  }
  as.numeric(unlist(each))
}

## The quantity that is furthest from its target, with the largest number of
## datasets that is needed by one that is not there
least_precise <- function(now, needed) {
  short <- now$precision > now$target
  worst <- which.max(now$precision / now$target)
  list(
    precision = now$precision[worst],
    target = now$target[worst],
    needed = if (any(short)) max(needed[short]) else 0
  )
}
