## =====================================================================
##  How precise are the results of a group, and how many datasets do they need?
## =====================================================================

## How precise a group is now: list(precision, target, needed). Only from what the study put in
## `measured`, and what the plan says of a task: its name, method and arguments
measure <- function(run, tasks) {
  study <- run$studies[[tasks[[1]]$study_folder]]
  name <- tasks[[1]]$row$target_type
  target <- as.numeric(tasks[[1]]$row$target)
  batches <- lapply(tasks, function(task) {
    save_waiting(run, task$folder)
    read_batches(task$folder)
  })
  results <- dplyr::bind_rows(Map(
    function(task, batches) results_of_task(task, run$tasks, batches),
    tasks,
    batches
  ))
  measured <- unique(unlist(lapply(do.call(c, unname(batches)), `[[`, "measured")))
  own <- study$functions[[name]]
  if (!is.function(own)) {
    return(least_precise(mcse_of_means(results, target, measured), name))
  }
  arguments <- sub("^arg_", "", grep("^arg_", names(tasks[[1]]$row), value = TRUE))
  gets <- intersect(names(results), c("task", "method", "dataset", arguments, measured))
  with_only_measured(own, setdiff(names(results), gets), {
    seed <- group_seed(run$seed, study$name, tasks[[1]]$group)
    least_precise(from_seed(seed, own(only_measured(results[gets]), target)), name)
  })
}


## ---- A target function gets only `measured` ----------------------------------------------

## R gives NULL for a column that is not there, and dplyr takes another object with that name.
## The precision would then be wrong without anyone knowing, so both are an error here.

## The results as a data frame of which a missing column is an error with $, [[ ]] and [ ]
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
    column <- setdiff(columns, names(x))[1]
    stop("the results have no column `", column, "`", call. = FALSE)
  }
}

## Runs `code`, which calls the target function `own`. An error says what to do when it may come
## from a column of `left_out`
with_only_measured <- function(own, left_out, code) {
  used <- intersect(names_used(own), left_out)
  elsewhere <- Filter(
    function(name) !is.function(get0(name, environment(own), ifnotfound = identity)),
    used
  )
  if (length(elsewhere) > 0) {
    stop(
      "the study also has an object `",
      elsewhere[1],
      "`, which would be used instead of the column. Give one of them another name. ",
      only_these_columns(elsewhere),
      call. = FALSE
    )
  }
  tryCatch(
    withCallingHandlers(code, warning = function(w) {
      # a tibble only warns
      said <- rlang::cnd_message(w)
      if (startsWith(said, "Unknown or uninitialised column") && any(words(said) %in% left_out)) {
        stop(said, call. = FALSE)
      }
    }),
    error = function(e) {
      said <- rlang::cnd_message(e)
      columns <- union(intersect(left_out, words(said)), used)
      if (length(columns) > 0) {
        said <- gsub("\\s*\n\\s*", " ", said)
        said <- paste0(only_these_columns(columns), ". R says: ", said)
      }
      stop(said, call. = FALSE)
    }
  )
}

only_these_columns <- function(columns) {
  columns <- paste0("`", columns, "`", collapse = ", ")
  paste0(
    "A target function gets only the columns of `measured`, `task`, `method`, `dataset` and the ",
    "plan's arguments, so not ",
    columns,
    ". If the precision needs it, change the study: put it in `measured`"
  )
}

words <- function(text) sub("[.]+$", "", unlist(regmatches(text, gregexpr("[[:alnum:]_.]+", text))))

## The names of variables that a function of the study uses and does not make itself, also in
## the study's other functions that it calls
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


## ---- What it needs -----------------------------------------------------------------------

## The function in `target_type` gives a row per quantity with its precision (such as an MCSE),
## its target and the datasets it needs. Of these the one that is furthest from its target, with
## the largest number that is needed by one that is not there.
least_precise <- function(now, name) {
  numbers <- c("precision", "target", "needed")
  usable <- is.data.frame(now) &&
    nrow(now) > 0 &&
    all(numbers %in% names(now)) &&
    all(vapply(now[numbers], function(x) is.numeric(x) && all(is.finite(x)), NA)) &&
    all(now$target > 0)
  if (!usable) {
    stop(name, "() gave no usable precision, target and needed", call. = FALSE)
  }
  short <- now$precision > now$target
  worst <- which.max(now$precision / now$target)
  list(
    precision = now$precision[worst],
    target = now$target[worst],
    needed = if (any(short)) max(now$needed[short]) else 0
  )
}

## `target_type` mcse: of the mean of every numeric column in `measured`, apart for each task
## and each combination of the other columns, such as a method
mcse_of_means <- function(results, target, measured) {
  number <- vapply(results[measured], function(x) is.numeric(x) || is.logical(x), NA)
  if (!any(number)) {
    stop("`measured` has no column with numbers", call. = FALSE)
  }
  belongs_to <- unique(c("task", intersect("method", names(results)), measured[!number]))
  for (name in measured[number]) {
    if (!all(is.finite(results[[name]]))) {
      stop("`measured` has missing or infinite values in the column ", name, call. = FALSE)
    }
  }
  # a number for each combination; a missing label is one like any other
  numbered <- lapply(results[belongs_to], function(column) match(column, unique(column)))
  quantity <- do.call(paste, unname(numbered))
  if (anyDuplicated(data.frame(quantity, results$dataset))) {
    stop(
      "A dataset has several numbers for one mean: add a column to `measured` that says ",
      "what each belongs to",
      call. = FALSE
    )
  }
  dplyr::bind_rows(lapply(results[measured[number]], function(column) {
    each <- split(column, quantity)
    precision <- vapply(
      each,
      function(x) if (all(x %in% c(0, 1))) mcse_proportion(x) else stats::sd(x) / sqrt(length(x)),
      1
    )
    data.frame(
      precision,
      target,
      needed = datasets_needed(precision, target, lengths(each)),
      row.names = NULL
    )
  }))
}
