## =====================================================================
##  Tasks: what each has and what it still needs
##
##  A row of the plan with `methods` is a task per method, each with its own folder:
##  <task>/<method>/. They have the same datasets, because a dataset's seed is made from the
##  name of the row.
##
##  A task's datasets are numbered 1, 2, 3, ... It uses the first ones that
##  succeed (with every method), as many as it was asked for. So its results do not depend on the
##  order of the batches, their size, or whether the run was interrupted.
## =====================================================================

## ---- Finding a task ----------------------------------------------------------------------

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
datasets_so_far <- function(batches, retry_failed) {
  datasets <- dplyr::bind_rows(
    data.frame(
      dataset = numeric(),
      seed = numeric(),
      seconds = numeric(),
      error = character(),
      warning = character()
    ),
    unname(lapply(batches, `[[`, "datasets"))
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

## A task's results: the rows of its datasets, with its arguments and labels, its target and
## its name
results_of_task <- function(task, tasks, batches = read_batches(task$folder)) {
  results <- dplyr::bind_rows(unname(lapply(batches, `[[`, "results")))
  if (nrow(results) == 0) {
    return(NULL)
  }
  results <- results[results$dataset %in% datasets_used(task, tasks), ]
  results <- results[order(results$dataset), ]
  from_plan <- cbind(for_results(task$row), task$row[c("measured_together", "task")])
  from_plan <- from_plan[setdiff(names(from_plan), names(results))]
  cbind(results, from_plan[rep(1, nrow(results)), , drop = FALSE], row.names = NULL)
}
