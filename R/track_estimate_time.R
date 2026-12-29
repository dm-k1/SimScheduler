## =====================================================================
##  How much time a run has taken and still needs, in core hours and on the clock. In every mode:
##  the budget needs it, the queue, the messages and the progress table. Only the numbers:
##  report_progress.R puts them in words
## =====================================================================

hours_spent <- function(run) {
  in_hours(
    run,
    sum(vapply(run$tasks, function(task) sum(task$datasets$seconds), 1))
  )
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

## NA while none is back
seconds_per_dataset <- function(task) {
  if (nrow(task$datasets) == 0) {
    NA_real_
  } else {
    stats::median(task$datasets$seconds)
  }
}

in_hours <- function(run, seconds) seconds * run$cores_per_worker / 3600

## What this run itself still costs, for its budget
hours_to_run_now <- function(run, ids = names(run$tasks)) {
  hours_expected(run, ids, function(task) to_run_now(task, run))
}
