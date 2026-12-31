## =====================================================================
##  Running the datasets of one batch
## =====================================================================

## ---- Running datasets -------------------------------------------------------

## Several datasets of one task, one after the other: its functions once for
## each. A failing one does not stop the others. This is all a worker does. It
## uses only what it is given, also the seeds: of each dataset one for the data
## and one for the analysis. `taken`: see taken_columns()
run_batch <- function(
  fns,
  arguments,
  datasets,
  seeds,
  analysis_seeds,
  taken
) {
  # a warning gets its colours and lines when it is given, so condition_text()
  # is too late for it
  withr::local_options(cli.condition_width = Inf, cli.num_colors = 1L)
  finished <- Map(
    function(dataset, seed, analysis_seed) {
      try_dataset(fns, arguments, dataset, seed, analysis_seed, taken)
    },
    datasets,
    seeds,
    analysis_seeds
  )
  results <- lapply(finished, `[[`, "results")
  list(
    # results that do not fit in one table are saved as they are: measuring
    # reports it
    results = tryCatch(dplyr::bind_rows(results), error = function(e) results),
    measured = unique(unlist(lapply(finished, `[[`, "measured"))),
    datasets = dplyr::bind_rows(lapply(finished, `[[`, "info"))
  )
}

## One dataset, with its time, its warnings and its error: list(results,
## measured, info), only `info` when it failed
try_dataset <- function(fns, arguments, dataset, seed, analysis_seed, taken) {
  started <- proc.time()[["elapsed"]]
  error <- NA_character_
  warned <- character()
  one <- tryCatch(
    withCallingHandlers(
      {
        returned <- run_dataset(
          fns,
          arguments,
          dataset,
          seed,
          analysis_seed
        )$returned
        results <- results_in(returned, taken)
        results$dataset <- rep(dataset, nrow(results))
        list(results = results, measured = names(returned$measured))
      },
      # a worker's warnings are seen by nobody, so they are saved
      warning = function(w) {
        warned <<- c(warned, condition_text(w))
        tryInvokeRestart("muffleWarning")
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
  one
}

## One dataset of one task, once, from start to finish. The seeds are all that
## differs from calling the study's functions yourself: `seed` for the data,
## `analysis_seed` for the rest. Gives list(data, returned).
run_dataset <- function(fns, arguments, dataset, seed, analysis_seed) {
  arguments$dataset <- dataset
  # also with `...`, generate does not see the method
  of_method <- if (!is.null(fns$method)) "method"
  for_data <- arguments[setdiff(names(arguments), of_method)]
  data <- from_seed(
    seed,
    call_with(fns$generate, arguments_for(fns$generate, for_data))
  )
  arguments <- arguments_for(fns$analyse, arguments)
  arguments$data <- data
  if (!is.null(fns$method)) {
    arguments$method <- fns$method
  }
  list(
    data = data,
    returned = from_seed(analysis_seed, call_with(fns$analyse, arguments))
  )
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
