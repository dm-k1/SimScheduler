## =====================================================================
##  The list of tasks: what each must have, has, failed and took. It decides
##  nothing
##
##  A row of the plan with `methods` is a task per method, each with its own
##  folder: <task>/<method>/. They have the same datasets, because the method is
##  not in a dataset's seed: see tool_seed.R.
##
##  A task's datasets are numbered 1, 2, 3, ... It uses the first ones that
##  succeed (with every method), as many as its target needs. All datasets up to
##  the last of these run with every method, also with one when another failed.
##  What ran after that one counts for nothing. So the results and what failed
##  do not depend on the order of the batches, their size, or whether the run
##  was interrupted.
## =====================================================================

## ---- The list ---------------------------------------------------------------

## How many tasks are these for the user? For the user a task is a row of the
## plan, also with `methods`: then it is done when all its methods are. In the
## code a task is one method of a row, and `group` is the row
count_rows <- function(tasks) {
  length(unique(vapply(tasks, `[[`, "", "group")))
}

## At the start: all tasks of the studies that were opened, in groups that are
## measured together, and the status of each group
list_tasks <- function(run) {
  run$tasks <- do.call(c, unname(lapply(run$studies, `[[`, "tasks")))
  if (anyDuplicated(names(run$tasks))) {
    cli::cli_abort("Two studies have the same name.", call = called_function())
  }
  group <- vapply(run$tasks, `[[`, "", "group")
  run$groups <- split(names(run$tasks), factor(group, unique(group)))
  run$status <- lapply(run$groups, function(ids) list(state = "waiting"))
}

## These datasets of a task are saved too
add_datasets <- function(run, id, datasets) {
  run$tasks[[id]]$datasets <- rbind(run$tasks[[id]]$datasets, datasets)
}


## ---- A task's datasets ------------------------------------------------------

failed_datasets <- function(task) {
  task$datasets$dataset[!is.na(task$datasets$error)]
}

## The datasets a task uses: the first that did not fail, as many as it must
## have. One that failed with one method is not used for the others either.
## `tasks`: all of them
datasets_used <- function(task, tasks) {
  failed <- unique(unlist(lapply(tasks[task$same_datasets], failed_datasets)))
  utils::head(
    setdiff(seq_len(task$wanted + length(failed)), failed),
    task$wanted
  )
}

## The number of the last dataset it uses, and so how many must run
last_dataset <- function(task, tasks) max(0, datasets_used(task, tasks))

datasets_missing <- function(task, tasks) {
  setdiff(seq_len(last_dataset(task, tasks)), task$datasets$dataset)
}

## How many it still needs. At most what it must have: with methods more can be
## missing, because those that failed with another method run too
datasets_short <- function(task, tasks) {
  min(task$wanted, length(datasets_missing(task, tasks)))
}

## Those it uses that are back
datasets_back <- function(task, tasks) {
  intersect(datasets_used(task, tasks), task$datasets$dataset)
}

## Those that failed, only up to the last one it uses. What ran early and failed
## after that one may never be needed, and in another run it does not run
failed_so_far <- function(task, tasks) {
  failed <- failed_datasets(task)
  failed[failed <= last_dataset(task, tasks)]
}


## ---- A task's results -------------------------------------------------------

## A task's results: the rows of the datasets it uses, with its arguments and
## labels, and its name. `all`: of every dataset up to the last of these, also
## what one method gave where another failed. A dataset that failed is a row
## without results, and the column `error` says why
results_of_task <- function(
  task,
  tasks,
  batches = read_batches(task$folder),
  all = FALSE
) {
  results <- dplyr::bind_rows(unname(lapply(batches, `[[`, "results")))
  if (nrow(results) > 0) {
    check_not_taken(setdiff(names(results), "dataset"), task$taken)
  }
  if (all) {
    failed <- task$datasets$dataset %in% failed_so_far(task, tasks)
    results <- track_add_failed(results, task$datasets[failed, ])
  }
  if (nrow(results) == 0) {
    return(NULL)
  }
  datasets <- if (all) {
    seq_len(last_dataset(task, tasks))
  } else {
    datasets_used(task, tasks)
  }
  results <- results[results$dataset %in% datasets, ]
  track_add_plan(results[order(results$dataset), ], task)
}

## With a row for each dataset that failed: `failed`, those of `datasets`
track_add_failed <- function(results, failed) {
  dplyr::bind_rows(
    results,
    data.frame(error = character()),
    failed[c("dataset", "error")]
  )
}

## With the arguments and labels of the task, and its name
track_add_plan <- function(results, task) {
  from_plan <- cbind(for_results(task$row), task$row["setting"])
  # what is NA in the plan can be a column of the results
  from_plan <- from_plan[setdiff(names(from_plan), names(results))]
  cbind(
    results,
    from_plan[rep(1, nrow(results)), , drop = FALSE],
    row.names = NULL
  )
}

## Without the datasets that failed. One that failed with one method is left out
## for all, so every method has the same ones. `results`: with all of them
without_failed <- function(results) {
  dataset <- paste(results$setting, results$dataset)
  failed <- unique(dataset[!is.na(results$error)])
  results <- results[!dataset %in% failed, names(results) != "error"]
  rownames(results) <- NULL
  results
}
