## =====================================================================
##  Tasks and their batches
##
##  <project>/batches/<study>/
##    asked_for.csv         how many datasets each task has been given so far, and for which
##                          target
##    <task>/task.rds       what cached() compares the code and arguments with
##    <task>/batch_001.rds  list(results, measured, datasets, master_seed, seeds_made_with):
##                          `measured` are the names of the columns to measure, `datasets` has per
##                          dataset its seed, seconds, error (NA: it succeeded) and warning
##
##  A row of the plan with `methods` is a task per method, each with its own folder:
##  <task>/<method>/. They have the same datasets, because a dataset's seed is made from the
##  name of the row.
##
##  A task's datasets are numbered 1, 2, 3, ... It uses the first ones that
##  succeed (with every method), as many as it was asked for. So its results do not depend on the
##  order of the batches, their size, or whether the run was interrupted.
## =====================================================================

## ---- Opening a study ---------------------------------------------------------------------

## A study with its tasks as they are now, from the plan and the saved batches.
## `seed`: the master seed; NULL: that of the saved batches. `to_run`: when the target has
## changed, how many datasets were asked for before no longer counts
open_study <- function(plan_file, seed = NULL, retry_failed = FALSE, to_run = FALSE) {
  name <- sub("[.]csv$", "", basename(plan_file))
  project <- dirname(dirname(plan_file))
  folder <- file.path(project, "batches", name)
  plan <- read_plan(plan_file)
  first <- first_saved_batch(folder)
  saved <- first$master_seed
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
  asked <- read_asked_for(folder)

  functions <- load_study(plan_file, seed)
  plan <- with_methods(plan, functions)
  tasks <- lapply(seq_len(nrow(plan)), function(i) {
    row <- plan[i, ]
    started <- length(batch_files(file.path(folder, row$id))) > 0
    before <- asked[match(row$id, asked$task), ]
    counts <- row$target_type != "count" && started && !(to_run && other_target(before, row))
    group <- if (is.na(row$measured_together)) row$task else row$measured_together
    task <- list(
      name = row$task,
      id = row$id,
      study = name,
      study_folder = folder,
      folder = file.path(folder, row$id),
      same_datasets = paste0(name, "/", plan$id[plan$task == row$task]),
      row = row,
      fns = functions_of(row, functions),
      arguments = arguments_of(plan, i),
      group = paste0(name, "/", group),
      batch = row$batch,
      wanted = max(
        if (row$target_type == "count") row$target else row$first,
        if (counts) before$datasets,
        na.rm = TRUE
      )
    )
    task$datasets <- datasets_so_far(task$folder, retry_failed)
    task
  })
  names(tasks) <- paste0(name, "/", plan$id)
  # a method that is new gets as many datasets as the others have
  wanted <- vapply(tasks, `[[`, 1, "wanted")
  tasks <- lapply(tasks, function(task) {
    task$wanted <- task$round <- max(wanted[task$same_datasets])
    task
  })
  list(
    name = name,
    plan_file = plan_file,
    seed = seed,
    old_seeds = !is.null(first) && !identical(first$seeds_made_with, seeds_made_with),
    folder = folder,
    functions = functions,
    tasks = tasks,
    progress_file = file.path(project, "progress", paste0(name, ".csv")),
    results_file = file.path(project, "results", "per_dataset", paste0(name, ".csv"))
  )
}

## One of a study's saved batches, for what they all share (NULL: there are none)
first_saved_batch <- function(folder) {
  files <- list.files(folder, "^batch_[0-9]+[.]rds$", recursive = TRUE, full.names = TRUE)
  if (length(files) > 0) readRDS(files[1])
}

## asked_for.csv as a table, without rows when there is none. A file from before the target
## was saved in it has NA there
read_asked_for <- function(folder) {
  file <- file.path(folder, "asked_for.csv")
  asked <- data.frame(
    task = character(),
    datasets = numeric(),
    target_type = character(),
    target = numeric()
  )
  if (file.exists(file)) {
    asked <- dplyr::bind_rows(
      asked,
      utils::read.csv(file, colClasses = c(task = "character", datasets = "numeric"))
    )
  }
  asked
}

## Was a task given its datasets for another target than the one in the plan now?
other_target <- function(asked, row) {
  !is.na(asked$target) && (asked$target_type != row$target_type || asked$target != row$target)
}

## The tasks of a row of the plan: one, or one per method. `method`: only that one
find_tasks <- function(opened, task, method = NULL) {
  tasks <- Filter(function(one) one$name == task, opened$tasks)
  if (length(tasks) == 0) {
    stop(opened$name, " has no task ", task, call. = FALSE)
  }
  if (is.null(method)) {
    return(tasks)
  }
  found <- Filter(function(one) identical(one$arguments$method, method), tasks)
  if (length(found) == 0) {
    stop(task, " has no method ", method, call. = FALSE)
  }
  found
}

find_task <- function(opened, task, method) {
  tasks <- find_tasks(opened, task, method)
  if (length(tasks) > 1) {
    methods <- vapply(tasks, function(one) one$arguments$method, "")
    stop("Give the `method`: ", toString(methods), call. = FALSE)
  }
  tasks[[1]]
}


## ---- A task's datasets -------------------------------------------------------------------

## Every dataset that has run. One that failed and later succeeded counts once,
## as succeeded. With retry_failed, the failed ones count as not run.
datasets_so_far <- function(folder, retry_failed) {
  datasets <- dplyr::bind_rows(
    data.frame(
      dataset = numeric(),
      seed = numeric(),
      seconds = numeric(),
      error = character(),
      warning = character()
    ),
    lapply(batch_files(folder), function(file) readRDS(file)$datasets)
  )
  datasets <- datasets[order(datasets$dataset, !is.na(datasets$error)), ]
  datasets <- datasets[!duplicated(datasets$dataset), ]
  if (retry_failed) datasets[is.na(datasets$error), ] else datasets
}

failed_datasets <- function(task) task$datasets$dataset[!is.na(task$datasets$error)]

## The datasets a task uses: the first that did not fail, as many as asked for. One that
## failed with one method is not used for the others either. `tasks`: all of them
datasets_used <- function(task, tasks) {
  failed <- unique(unlist(lapply(tasks[task$same_datasets], failed_datasets)))
  utils::head(setdiff(seq_len(task$wanted + length(failed)), failed), task$wanted)
}

datasets_missing <- function(task, tasks) {
  setdiff(datasets_used(task, tasks), task$datasets$dataset)
}


## ---- A task's results --------------------------------------------------------------------

results_of <- function(opened) {
  short <- sum(vapply(
    opened$tasks,
    function(task) length(datasets_missing(task, opened$tasks)) > 0,
    NA
  ))
  if (short > 0) {
    warning(short, " tasks do not have all their datasets yet", call. = FALSE)
  }
  dplyr::bind_rows(lapply(opened$tasks, results_of_task, opened$tasks))
}

## A task's results: the rows of its datasets, with its arguments and labels, its target and
## its name
results_of_task <- function(task, tasks) {
  results <- dplyr::bind_rows(lapply(batch_files(task$folder), function(file) {
    readRDS(file)$results
  }))
  if (nrow(results) == 0) {
    return(NULL)
  }
  results <- results[results$dataset %in% datasets_used(task, tasks), ]
  results <- results[order(results$dataset), ]
  from_plan <- cbind(for_results(task$row), task$row[c("measured_together", "task")])
  from_plan <- from_plan[setdiff(names(from_plan), names(results))]
  cbind(results, from_plan[rep(1, nrow(results)), , drop = FALSE], row.names = NULL)
}

## The names of the columns its function gave as `measured`
measured_columns <- function(task) {
  unique(unlist(lapply(batch_files(task$folder), function(file) readRDS(file)$measured)))
}
