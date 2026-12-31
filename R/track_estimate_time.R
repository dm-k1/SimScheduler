## =====================================================================
##  How much time a run has taken and still needs, in core hours and on the
##  clock. In every mode: the budget needs it, the queue, the messages and the
##  progress table. Only the numbers: report_progress.R puts them in words
## =====================================================================

hours_spent <- function(run) {
  in_hours(
    run,
    sum(vapply(run$tasks, function(task) sum(task$datasets$seconds), 1))
  )
}

## Per task: the datasets it lacks, times its median seconds per dataset. NA
## while none is back, 0 for a task that is set aside. `lacks`: which datasets a
## task lacks
hours_expected <- function(
  run,
  ids = names(run$tasks),
  lacks = function(task) datasets_missing(task, run$tasks)
) {
  vapply(
    run$tasks[ids],
    function(task) {
      missing <- lacks(task)
      if (is_aside(run, task) || length(missing) == 0) {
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

## The datasets of each task that this run still runs: 0 when its group is over
datasets_to_run <- function(run) {
  vapply(
    run$tasks,
    function(task) {
      if (is_over(run, task$group)) 0L else length(to_run_now(task, run))
    },
    1L
  )
}

## The time on the clock that this run still takes, and after an estimate the
## full run:
##   not_timed       rows that still run, with a method without a dataset back
##   seconds         NA while there are such tasks
##   at_least        a group can need more once it is measured
##   not_measured groups of which an estimate does not know yet what they need
##   after seconds of the full run, NA while there are such groups
##   after_at_least The last three only for an estimate
time_left <- function(run) {
  each <- vapply(run$tasks, seconds_per_dataset, 1)
  batch <- vapply(run$tasks, function(task) as.numeric(task$batch), 1)
  to_run <- datasets_to_run(run)
  open <- to_run > 0
  # what runs already takes less time now; over the budget nothing else starts
  at_worker <- vapply(run$running, `[[`, "", "task")
  datasets <- vapply(run$running, function(one) length(one$work$datasets), 1L)
  had <- vapply(run$running, function(one) seconds_since(one$started), 1)
  running <- pmax(0, datasets * each[at_worker] - had)
  waiting <- vapply(
    names(run$tasks),
    function(id) max(0, to_run[[id]] - sum(datasets[at_worker == id])),
    1
  )
  if (run$over_budget) {
    waiting[] <- 0
  }
  measured <- vapply(run$tasks, function(task) task$target$measured, NA)
  estimate <- run$settings$only_first_round
  left <- list(
    not_timed = count_rows(run$tasks[open & is.na(each)]),
    seconds = on_the_clock(
      each[open],
      waiting[open],
      batch[open],
      run$settings$workers,
      running[!is.na(running)]
    ),
    at_least = !estimate && !run$over_budget && any(open & measured)
  )
  if (!estimate) {
    return(left)
  }
  over <- vapply(names(run$groups), function(group) is_over(run, group), NA)
  missing <- vapply(
    run$tasks,
    function(task) {
      if (is_aside(run, task)) 0L else length(datasets_missing(task, run$tasks))
    },
    1L
  )
  more <- missing > 0
  c(
    left,
    not_measured = sum(!over),
    after = if (all(over)) {
      on_the_clock(each[more], missing[more], batch[more], run$settings$workers)
    } else {
      NA_real_
    },
    after_at_least = any(more & measured)
  )
}

## Seconds until these datasets are back when no worker waits, and never less
## than the longest batch. `each`: seconds per dataset. `running`: the seconds
## that batches at a worker still take
on_the_clock <- function(each, datasets, batch, workers, running = 0) {
  batches <- each * pmin(datasets, batch)
  total <- sum(each * datasets, running)
  max(0, total / max(1, workers), batches, running)
}
