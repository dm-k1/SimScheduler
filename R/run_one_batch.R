## =====================================================================
##  Running the datasets of one batch
## =====================================================================

## ---- Running datasets -------------------------------------------------------

## Several datasets of one task, one after the other: its functions once for
## each. A failing one does not stop the others. This is all a worker does. It
## uses only what it is given, also the seeds: of each dataset one for the data
## and one for the analysis. `taken`: see taken_columns(). `full`: also give, by
## the number of the dataset, `data`, what `generate` made, and `errors`, the
## errors themselves. A saved batch has only their text
run_batch <- function(
  fns,
  arguments,
  datasets,
  seeds,
  analysis_seeds,
  taken,
  full = FALSE
) {
  # a warning gets its colours and lines when it is given, so condition_text()
  # is too late for it
  withr::local_options(cli.condition_width = Inf, cli.num_colors = 1L)
  finished <- Map(
    function(dataset, seed, analysis_seed) {
      try_dataset(fns, arguments, dataset, seed, analysis_seed, taken, full)
    },
    datasets,
    seeds,
    analysis_seeds
  )
  results <- lapply(finished, `[[`, "results")
  batch <- list(
    # results that do not fit in one table are saved as they are: measuring
    # reports it
    results = tryCatch(dplyr::bind_rows(results), error = function(e) results),
    measured = unique(unlist(lapply(finished, `[[`, "measured"))),
    datasets = dplyr::bind_rows(lapply(finished, `[[`, "info"))
  )
  if (full) {
    names(finished) <- datasets
    # in a list, because the data can be NULL
    made <- Filter(Negate(is.null), lapply(finished, `[[`, "made"))
    batch$data <- lapply(made, `[[`, "data")
    batch$errors <- Filter(Negate(is.null), lapply(finished, `[[`, "failure"))
  }
  batch
}

## One dataset, with its time, its warnings and its error: list(results,
## measured, info, made, failure). `made`: list(data), as far as it came.
## `failure`: the error itself, and with `full` the calls that led to it. When it failed there are no results
try_dataset <- function(
  fns,
  arguments,
  dataset,
  seed,
  analysis_seed,
  taken,
  full
) {
  started <- proc.time()[["elapsed"]]
  error <- NA_character_
  warned <- character()
  made <- failure <- NULL
  here <- environment()
  arguments$dataset <- dataset
  # also with `...`, neither function gets these as an argument of its own
  arguments <- arguments[setdiff(names(arguments), of_the_method(fns))]
  one <- tryCatch(
    withCallingHandlers(
      {
        data <- make_data(fns, arguments, seed)
        made <- list(data = data)
        returned <- analyse_data(fns, data, dataset, analysis_seed)
        results <- results_in(returned, taken)
        results$dataset <- rep(dataset, nrow(results))
        list(results = results, measured = names(returned$measured))
      },
      # a worker's warnings are seen by nobody, so they are saved
      warning = function(w) {
        warned <<- c(warned, condition_text(w))
        tryInvokeRestart("muffleWarning")
      },
      # only here are the calls that led to it still there
      error = function(e) {
        if (full) {
          e$trace <- e$trace %||% rlang::trace_back(top = here)
        }
        failure <<- e
      }
    ),
    error = function(e) {
      error <<- condition_text(e)
      list()
    }
  )
  one$info <- data.frame(
    dataset,
    seed,
    seconds = proc.time()[["elapsed"]] - started,
    error,
    warning = if (length(warned) > 0) {
      paste(unique(warned), collapse = "\n")
    } else {
      NA_character_
    }
  )
  one$made <- made
  one$failure <- failure
  one
}

## The data of one dataset. The seed is all that differs from calling the
## study's function yourself, and so it is for the analysis. `arguments`: those
## of the task, with `dataset` and without the method
make_data <- function(fns, arguments, seed) {
  from_seed(
    seed,
    call_with(fns$generate, arguments_for(fns$generate, arguments))
  )
}

## What `analyse` returned for these data. It gets only what is assigned to it
analyse_data <- function(fns, data, dataset, seed) {
  gets <- fns$assigned
  gets$data <- data
  if ("dataset" %in% names(formals(fns$analyse))) {
    gets$dataset <- dataset
  }
  if (!is.null(fns$method)) {
    gets$method <- fill_in(fns$method, fns$settings)
  }
  from_seed(seed, call_with(fns$analyse, gets))
}

## With quote: data that are R code themselves, such as a call, are passed and
## not run
call_with <- function(fn, arguments) do.call(fn, arguments, quote = TRUE)

## What the function in `analyse` returned, as one table: `measured` with the
## columns of `other`
results_in <- function(one, taken) {
  if (!is.list(one) || !is.data.frame(one[["measured"]])) {
    cli::cli_abort(
      "The function in {.code analyse} must return a list with a data frame {.code measured}.",
      call = called_function()
    )
  }
  unknown <- setdiff(names(one), c("measured", "other"))
  if (length(unknown) > 0) {
    cli::cli_abort(
      "The list may only have {.code measured} and {.code other}, not {.code {unknown}}.",
      call = called_function()
    )
  }
  other <- one[["other"]]
  if (is.null(other)) {
    results <- one$measured
  } else if (!is.data.frame(other) || nrow(other) != nrow(one$measured)) {
    cli::cli_abort(
      "{.code other} must be a data frame with as many rows as {.code measured}.",
      call = called_function()
    )
  } else {
    results <- cbind(one$measured, other)
  }
  check_not_taken(names(results), taken)
  if (anyDuplicated(names(results))) {
    cli::cli_abort(
      "{.code measured} and {.code other} have a column with the same name.",
      call = called_function()
    )
  }
  results
}
