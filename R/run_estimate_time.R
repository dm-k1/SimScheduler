## =====================================================================
##  How much time a run has taken and still needs, in core hours and on the clock. In every mode:
##  the budget needs it, the queue, the messages and the progress table. Only the numbers:
##  run_report_progress.R puts them in words
## =====================================================================

hours_spent <- function(run) {
  in_hours(run, sum(vapply(run$tasks, function(task) sum(task$datasets$seconds), 1)))
}

## Per task: the datasets it lacks, times its median seconds per dataset. NA while
## none is back, 0 for a task that is set aside. `lacks`: which datasets a task lacks
hours_expected <- function(
  run,
  ids = names(run$tasks),
  lacks = function(task) datasets_missing(task, run$tasks)
) {
  vapply(
    run$tasks[ids],
    function(task) {
      aside <- startsWith(run$status[[task$group]]$state, "set aside")
      missing <- lacks(task)
      if (aside || length(missing) == 0) {
        return(0)
      }
      in_hours(run, length(missing) * seconds_per_dataset(task))
    },
    1
  )
}

## How long each of these batches will take: Inf while no dataset of its task is back, so what is
## not known yet goes before the rest
expected_seconds <- function(run, batches) {
  ids <- vapply(batches, `[[`, "", "task")
  each <- vapply(run$tasks[unique(ids)], seconds_per_dataset, 1)
  each[is.na(each)] <- Inf
  datasets <- vapply(batches, function(batch) length(batch$work$datasets), 1L)
  unname(datasets * each[ids])
}

## NA while none is back
seconds_per_dataset <- function(task) {
  if (nrow(task$datasets) == 0) NA_real_ else stats::median(task$datasets$seconds)
}

in_hours <- function(run, seconds) seconds * run$cores_per_worker / 3600

## What this run itself still costs, for its budget
hours_to_run_now <- function(run, ids = names(run$tasks)) {
  hours_expected(run, ids, function(task) to_run_now(task, run))
}
