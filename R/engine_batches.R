## =====================================================================
##  One batch: running its datasets, and its file
## =====================================================================

## ---- Running datasets --------------------------------------------------------------------

## Several datasets of one task, one after the other: its functions once for each. A failing
## one does not stop the others. This is all a worker does. It gets only what it is given.
run_batch <- function(fns, arguments, datasets, seeds) {
  finished <- Map(
    function(dataset, seed) {
      started <- proc.time()[["elapsed"]]
      one <- tryCatch(
        {
          one <- run_dataset(fns, arguments, dataset, seed)
          results <- results_in(one$returned)
          results$dataset <- rep(dataset, nrow(results))
          list(results = results, measured = names(one$returned$measured), error = NA_character_)
        },
        error = function(e) list(error = rlang::cnd_message(e))
      )
      seconds <- proc.time()[["elapsed"]] - started
      one$info <- data.frame(dataset, seed, seconds, error = one$error)
      one
    },
    datasets,
    seeds
  )
  results <- lapply(finished, `[[`, "results")
  list(
    # results that do not fit in one table are saved as they are: measuring reports it
    results = tryCatch(dplyr::bind_rows(results), error = function(e) results),
    measured = unique(unlist(lapply(finished, `[[`, "measured"))),
    datasets = dplyr::bind_rows(lapply(finished, `[[`, "info"))
  )
}

## One dataset of one task, once, from start to finish. The seed is all that differs from
## calling the study's functions yourself. The analysis has a seed of its own, made from the
## dataset's and the method's name. Gives list(data, returned).
run_dataset <- function(fns, arguments, dataset, seed) {
  arguments$dataset <- dataset
  data <- from_seed(seed, call_with(fns$generate, arguments_for(fns$generate, arguments)))
  analysis_seed <- seeds_of(seed, "analysis", arguments$method %||% "", dataset)
  arguments <- arguments_for(fns$analyse, arguments)
  arguments$data <- data
  if (!is.null(fns$method)) {
    arguments$method <- fns$method
  }
  list(data = data, returned = from_seed(analysis_seed, call_with(fns$analyse, arguments)))
}

## With quote: data that are R code themselves, such as a call, are passed and not run
call_with <- function(fn, arguments) do.call(fn, arguments, quote = TRUE)

from_seed <- function(seed, code) {
  withr::with_seed(
    seed,
    code,
    .rng_kind = "Mersenne-Twister",
    .rng_normal_kind = "Inversion",
    .rng_sample_kind = "Rejection"
  )
}

## What the function in `analyse` returned, as one table: `measured` with the columns of `other`
results_in <- function(one) {
  if (!is.list(one) || !is.data.frame(one[["measured"]])) {
    stop("The function in `analyse` must return a list with a data frame `measured`", call. = FALSE)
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
    stop("`other` must be a data frame with as many rows as `measured`", call. = FALSE)
  } else {
    results <- cbind(one$measured, other)
  }
  if (any(c("dataset", "task") %in% names(results))) {
    stop("The results have a column `dataset` or `task`: SimScheduler adds these", call. = FALSE)
  }
  if (anyDuplicated(names(results))) {
    stop("`measured` and `other` have a column with the same name", call. = FALSE)
  }
  results
}

## The seed R starts each dataset with, from the master seed and the dataset's name.
## Not one per batch, so the batch size does not change the results.
seeds_of <- function(master_seed, study, task, datasets) {
  seeds <- vapply(
    paste(study, task, datasets),
    function(name) {
      digest::digest2int(name, seed = as.integer(master_seed))
    },
    1L,
    USE.NAMES = FALSE
  )
  abs(seeds) %% .Machine$integer.max
}


## ---- Files -------------------------------------------------------------------------------

batch_file <- function(folder, number) file.path(folder, sprintf("batch_%03d.rds", number))

batch_files <- function(folder) list.files(folder, "^batch_[0-9]+[.]rds$", full.names = TRUE)

## The files of new batches: the smallest numbers that are not there, and not `promised` to a
## batch that is still to come
free_files <- function(folder, how_many, promised) {
  taken <- c(batch_files(folder), promised)
  utils::head(setdiff(batch_file(folder, seq_len(length(taken) + how_many)), taken), how_many)
}

save_batch <- function(batch, file) {
  if (file.exists(file)) {
    stop(file, " exists already: is another run using this study?")
  }
  write_whole(file, function(partial) saveRDS(batch, partial))
}

## Write under another name, then rename: a run that stops leaves no half files
write_whole <- function(file, write) {
  dir.create(dirname(file), recursive = TRUE, showWarnings = FALSE)
  partial <- tempfile(tmpdir = dirname(file), fileext = ".partial")
  write(partial)
  if (!file.rename(partial, file)) stop("Could not write ", file)
}
