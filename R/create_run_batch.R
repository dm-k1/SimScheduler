## =====================================================================
##  Running the datasets of one batch
## =====================================================================

## ---- Running datasets --------------------------------------------------------------------

## Several datasets of one task, one after the other: its functions once for each. A failing
## one does not stop the others. This is all a worker does. It uses only what it is given,
## also the seeds: of each dataset one for the data and one for the analysis.
run_batch <- function(fns, arguments, datasets, seeds, analysis_seeds) {
  finished <- Map(
    function(dataset, seed, analysis_seed) {
      started <- proc.time()[["elapsed"]]
      warned <- character()
      one <- tryCatch(
        withCallingHandlers(
          {
            one <- run_dataset(fns, arguments, dataset, seed, analysis_seed)
            results <- results_in(one$returned)
            results$dataset <- rep(dataset, nrow(results))
            list(
              results = results,
              measured = names(one$returned$measured),
              error = NA_character_
            )
          },
          # a worker's warnings are seen by nobody, so they are saved
          warning = function(w) {
            warned <<- c(warned, rlang::cnd_message(w))
            tryInvokeRestart("muffleWarning")
          }
        ),
        error = function(e) list(error = rlang::cnd_message(e))
      )
      seconds <- proc.time()[["elapsed"]] - started
      one$info <- data.frame(
        dataset,
        seed,
        seconds,
        error = one$error,
        warning = if (length(warned) > 0) {
          paste(unique(warned), collapse = "\n")
        } else {
          NA_character_
        }
      )
      one
    },
    datasets,
    seeds,
    analysis_seeds
  )
  results <- lapply(finished, `[[`, "results")
  list(
    # results that do not fit in one table are saved as they are: measuring reports it
    results = tryCatch(dplyr::bind_rows(results), error = function(e) results),
    measured = unique(unlist(lapply(finished, `[[`, "measured"))),
    datasets = dplyr::bind_rows(lapply(finished, `[[`, "info"))
  )
}

## One dataset of one task, once, from start to finish. The seeds are all that differs
## from calling the study's functions yourself: `seed` for the data, `analysis_seed` for the rest.
## Gives list(data, returned).
run_dataset <- function(fns, arguments, dataset, seed, analysis_seed) {
  arguments$dataset <- dataset
  data <- from_seed(
    seed,
    call_with(fns$generate, arguments_for(fns$generate, arguments))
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

## With quote: data that are R code themselves, such as a call, are passed and not run
call_with <- function(fn, arguments) do.call(fn, arguments, quote = TRUE)

## What the function in `analyse` returned, as one table: `measured` with the columns of `other`
results_in <- function(one) {
  if (!is.list(one) || !is.data.frame(one[["measured"]])) {
    stop(
      "The function in `analyse` must return a list with a data frame `measured`",
      call. = FALSE
    )
  }
  unknown <- setdiff(names(one), c("measured", "other"))
  if (length(unknown) > 0) {
    stop(
      "The list may only have `measured` and `other`, not ",
      toString(unknown),
      call. = FALSE
    )
  }
  other <- one[["other"]]
  if (is.null(other)) {
    results <- one$measured
  } else if (!is.data.frame(other) || nrow(other) != nrow(one$measured)) {
    stop(
      "`other` must be a data frame with as many rows as `measured`",
      call. = FALSE
    )
  } else {
    results <- cbind(one$measured, other)
  }
  if (any(c("dataset", "task") %in% names(results))) {
    stop(
      "The results have a column `dataset` or `task`: SimScheduler adds these",
      call. = FALSE
    )
  }
  if (anyDuplicated(names(results))) {
    stop(
      "`measured` and `other` have a column with the same name",
      call. = FALSE
    )
  }
  results
}
