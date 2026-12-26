## =====================================================================
##  One batch: running its datasets, and its file
## =====================================================================

## ---- Running datasets --------------------------------------------------------------------

## Several datasets of one task, one after the other; a failing one does not stop the
## others. This is all a worker does. It gets only what it is given.
run_batch <- function(generate, analyse, condition, datasets, seeds) {
  finished <- Map(
    function(dataset, seed) {
      started <- proc.time()[["elapsed"]]
      results <- tryCatch(
        run_dataset(generate, analyse, condition, dataset, seed)$results,
        error = identity
      )
      error <- if (inherits(results, "error")) {
        rlang::cnd_message(results)
      } else if (!is.data.frame(results)) {
        "analyse() did not return a data frame"
      } else if (any(c("dataset", "task") %in% names(results))) {
        "analyse() returned a column `dataset` or `task`: SimScheduler adds these"
      } else {
        NA_character_
      }
      if (is.na(error)) {
        results$dataset <- rep(dataset, nrow(results))
      }
      seconds <- proc.time()[["elapsed"]] - started
      list(results = if (is.na(error)) results, info = data.frame(dataset, seed, seconds, error))
    },
    datasets,
    seeds
  )
  results <- lapply(finished, `[[`, "results")
  list(
    # results that do not fit in one table are saved as they are: measuring reports it
    results = tryCatch(dplyr::bind_rows(results), error = function(e) results),
    datasets = dplyr::bind_rows(lapply(finished, `[[`, "info"))
  )
}

## One dataset of one task, once: makes the data and analyses them. The seed is all
## that differs from calling the study's two functions yourself.
run_dataset <- function(generate, analyse, condition, dataset, seed) {
  withr::with_seed(
    seed,
    {
      data <- generate(condition, dataset)
      list(data = data, results = analyse(condition, data, dataset))
    },
    .rng_kind = "Mersenne-Twister",
    .rng_normal_kind = "Inversion",
    .rng_sample_kind = "Rejection"
  )
}

## The seed R starts each dataset with, from the master seed and the dataset's name.
## Not one per batch, so the batch size does not change the results. A study may
## set seeds of its own as well, from the same master seed (load_study()).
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

## The smallest batch numbers without a file
free_numbers <- function(folder, how_many) {
  taken <- as.integer(gsub("\\D", "", basename(batch_files(folder))))
  utils::head(setdiff(seq_len(length(taken) + how_many), taken), how_many)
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
