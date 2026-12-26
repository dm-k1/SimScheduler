## =====================================================================
##  Tasks and their batches
##
##  <project>/batches/<study>/
##    asked_for.csv         how many datasets each task has been given so far
##    <task>/task.rds       what cached() compares the code and condition with
##    <task>/batch_001.rds  list(results, datasets, master_seed): and per
##                          dataset its seed, seconds and error (NA: it succeeded)
##
##  A task's datasets are numbered 1, 2, 3, ... It uses the first ones that
##  succeed, as many as it was asked for. So its results do not depend on the
##  order of the batches, their size, or whether the run was interrupted.
## =====================================================================

## ---- Running datasets -------------------------------------------------------------------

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


## ---- Files ------------------------------------------------------------------------------

## Write under another name, then rename: a run that stops leaves no half files
write_whole <- function(file, write) {
  dir.create(dirname(file), recursive = TRUE, showWarnings = FALSE)
  partial <- tempfile(tmpdir = dirname(file), fileext = ".partial")
  write(partial)
  if (!file.rename(partial, file)) stop("Could not write ", file)
}

batch_file <- function(folder, number) file.path(folder, sprintf("batch_%03d.rds", number))

batch_files <- function(folder) list.files(folder, "^batch_[0-9]+[.]rds$", full.names = TRUE)

save_batch <- function(batch, file) {
  if (file.exists(file)) {
    stop(file, " exists already: is another run using this study?")
  }
  write_whole(file, function(partial) saveRDS(batch, partial))
}

## The smallest batch numbers without a file
free_numbers <- function(folder, how_many) {
  taken <- as.integer(gsub("\\D", "", basename(batch_files(folder))))
  utils::head(setdiff(seq_len(length(taken) + how_many), taken), how_many)
}


## ---- The state of a task ----------------------------------------------------------------

## The master seed of a study's saved batches (NULL: there are none)
saved_seed <- function(folder) {
  files <- Sys.glob(file.path(folder, "*", "batch_*.rds"))
  if (length(files) > 0) readRDS(files[1])$master_seed
}

## A study with its tasks as they are now, from the plan and the saved batches.
## `seed`: the master seed; NULL: that of the saved batches
open_study <- function(plan_file, seed = NULL, retry_failed = FALSE) {
  name <- sub("[.]csv$", "", basename(plan_file))
  project <- dirname(dirname(plan_file))
  folder <- file.path(project, "batches", name)
  plan <- read_plan(plan_file)
  saved <- saved_seed(folder)
  seed <- seed %||% saved %||% 0
  if (!is.null(saved) && saved != seed) {
    stop(
      folder,
      " has batches with master seed ",
      saved,
      ", not ",
      seed,
      ". Move or delete that folder to run the study with another seed.",
      call. = FALSE
    )
  }
  asked_file <- file.path(folder, "asked_for.csv")
  asked <- if (file.exists(asked_file)) utils::read.csv(asked_file, colClasses = c("character", NA))

  tasks <- lapply(seq_len(nrow(plan)), function(i) {
    row <- plan[i, ]
    started <- length(batch_files(file.path(folder, row$task))) > 0
    before <- if (row$precision_measure != "none" && started) {
      asked$datasets[match(row$task, asked$task)]
    }
    group <- if (is.na(row$measured_together)) row$task else row$measured_together
    task <- list(
      name = row$task,
      study = name,
      folder = file.path(folder, row$task),
      row = row,
      condition = condition_of(plan, i),
      group = paste0(name, "/", group),
      batch = row$batch,
      wanted = max(row$first, before, na.rm = TRUE)
    )
    task$datasets <- datasets_so_far(task$folder, retry_failed)
    task
  })
  names(tasks) <- paste0(name, "/", plan$task)
  list(
    name = name,
    plan_file = plan_file,
    seed = seed,
    folder = folder,
    functions = load_study(plan_file, seed),
    tasks = tasks,
    progress_file = file.path(project, "progress", paste0(name, ".csv")),
    results_file = file.path(project, "results", "per_dataset", paste0(name, ".csv"))
  )
}

## Every dataset that has run. One that failed and later succeeded counts once,
## as succeeded. With retry_failed, the failed ones count as not run.
datasets_so_far <- function(folder, retry_failed) {
  datasets <- dplyr::bind_rows(
    data.frame(dataset = numeric(), seed = numeric(), seconds = numeric(), error = character()),
    lapply(batch_files(folder), function(file) readRDS(file)$datasets)
  )
  datasets <- datasets[order(datasets$dataset, !is.na(datasets$error)), ]
  datasets <- datasets[!duplicated(datasets$dataset), ]
  if (retry_failed) datasets[is.na(datasets$error), ] else datasets
}

failed_datasets <- function(task) task$datasets$dataset[!is.na(task$datasets$error)]

## The datasets a task uses: the first that did not fail, as many as asked for
datasets_used <- function(task) {
  failed <- failed_datasets(task)
  utils::head(setdiff(seq_len(task$wanted + length(failed)), failed), task$wanted)
}

datasets_missing <- function(task) setdiff(datasets_used(task), task$datasets$dataset)

## A task's results: the rows of its datasets, with the columns of its plan row
results_of_task <- function(task) {
  results <- dplyr::bind_rows(lapply(batch_files(task$folder), function(file) {
    readRDS(file)$results
  }))
  if (nrow(results) == 0) {
    return(NULL)
  }
  results <- results[results$dataset %in% datasets_used(task), ]
  results <- results[order(results$dataset), ]
  from_plan <- task$row[setdiff(names(task$row), names(results))]
  cbind(results, from_plan[rep(1, nrow(results)), , drop = FALSE], row.names = NULL)
}


## ---- Looking at results -----------------------------------------------------------------

#' Run one dataset again
#'
#' Makes one dataset and analyses it, with the seed it has in a run and the
#' present code. Works for any dataset, also one that never ran. Saves nothing.
#'
#' @param study The study's name, when the working folder is its project or the
#'   folder around it, or else its plan file.
#' @param task,dataset Which one, as in the columns of the results.
#' @returns A list with `data`, what the study's function in `generate` made, and
#'   `results`, what `analyse()` gave.
#' @family results
#' @export
#' @examples
#' plan <- example_study()
#' one <- run_one(plan, "sample_of_skewed_n10", 7)
#' one$data
#' one$results
run_one <- function(study, task, dataset) {
  opened <- open_study(plan_file_of(study))
  task <- find_task(opened, task)
  seed <- seeds_of(opened$seed, opened$name, task$name, dataset)
  functions <- opened$functions
  run_dataset(
    functions[[task$condition$generate]],
    functions$analyse,
    task$condition,
    dataset,
    seed
  )
}

#' Read a saved batch, or run it again
#'
#' `read_batch()` gives a batch as it was saved. `rerun_batch()` runs the same
#' datasets again with the present code, to compare. It saves nothing.
#'
#' @inheritParams run_one
#' @param task The task, as in the column `task` of the results.
#' @param number The number of the batch.
#' @returns A list with `results`, and `datasets`: per dataset its
#'   seed, seconds and error (`NA`: it succeeded). `read_batch()` also gives the
#'   `master_seed`.
#' @family results
#' @export
#' @examples
#' plan <- example_study()
#' run_plans(plan, workers = 0, budget = 1)
#' batch <- read_batch(plan, "sample_of_skewed_n10", 1)
#' identical(batch$results, rerun_batch(plan, "sample_of_skewed_n10", 1)$results)
read_batch <- function(study, task, number) {
  opened <- open_study(plan_file_of(study))
  readRDS(batch_file(find_task(opened, task)$folder, number))
}

#' @rdname read_batch
#' @export
rerun_batch <- function(study, task, number) {
  opened <- open_study(plan_file_of(study))
  condition <- find_task(opened, task)$condition
  datasets <- read_batch(study, task, number)$datasets
  functions <- opened$functions
  run_batch(
    functions[[condition$generate]],
    functions$analyse,
    condition,
    datasets$dataset,
    datasets$seed
  )
}

find_task <- function(opened, task) {
  opened$tasks[[paste0(opened$name, "/", task)]] %||%
    stop(opened$name, " has no task ", task, call. = FALSE)
}

#' Read the results of a study
#'
#' `read_results()` gives every result so far, with a warning when some tasks do
#' not have all their datasets yet. `save_results()` writes them to
#' `results/per_dataset/<study>.csv` in the project folder: [run_plans()] does
#' that itself when a study is done. `summarise_plan()` gives them to the
#' study's own `summarise_study()`, which makes the results tables.
#'
#' The file has a row per row that `analyse()` gave, with the master seed, `task`
#' and `dataset` (what [run_one()] needs) and the condition. Columns that hold
#' tables themselves are only in `read_results()`.
#'
#' @inheritParams run_one
#' @param ... What `summarise_study()` takes besides the results.
#' @returns `read_results()`: a data frame. `save_results()`: the name of the
#'   file. `summarise_plan()`: what `summarise_study()` returns.
#' @family results
#' @export
#' @examples
#' plan <- example_study()
#' run_plans(plan, workers = 0, budget = 1)
#' head(read_results(plan))
#' summarise_plan(plan)
read_results <- function(study) results_of(open_study(plan_file_of(study)))

results_of <- function(opened) {
  short <- sum(vapply(opened$tasks, function(task) length(datasets_missing(task)) > 0, NA))
  if (short > 0) {
    warning(short, " tasks do not have all their datasets yet", call. = FALSE)
  }
  dplyr::bind_rows(lapply(opened$tasks, results_of_task))
}

## The columns on how much to run stay out of it: they say nothing about a result
#' @rdname read_results
#' @export
save_results <- function(study) {
  opened <- open_study(plan_file_of(study))
  results <- results_of(opened)
  plan <- names(opened$tasks[[1]]$row)
  not_condition <- plan[match("precision_measure", plan):length(plan)]
  first <- c("task", "dataset", intersect(plan, names(results)))
  results <- results[setdiff(unique(c(first, names(results))), setdiff(not_condition, "task"))]
  results <- cbind(
    master_seed = rep(opened$seed, nrow(results)),
    results[!vapply(results, is.list, NA)]
  )
  write_whole(opened$results_file, function(partial) {
    utils::write.csv(results, partial, row.names = FALSE, na = "")
  })
  opened$results_file
}

#' @rdname read_results
#' @export
summarise_plan <- function(study, ...) {
  opened <- open_study(plan_file_of(study))
  results <- results_of(opened)
  # a seed, for a study that draws random numbers here (a bootstrap)
  withr::with_seed(
    seeds_of(opened$seed, opened$name, "summarise_study", 0),
    opened$functions$summarise_study(results, ...)
  )
}
