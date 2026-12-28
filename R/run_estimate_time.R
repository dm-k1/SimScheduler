## =====================================================================
##  How much time a run has taken and still needs, in core hours and on the clock. In every mode:
##  the budget needs it, the messages, and the progress table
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


## ---- In words ----------------------------------------------------------------------------

expected_in_words <- function(run, expected) {
  unknown <- sum(is.na(expected))
  hours <- sum(expected, na.rm = TRUE)
  paste0(
    in_words(hours, "about "),
    " more expected (",
    time_in_words(run, hours),
    ")",
    if (unknown > 0) paste0(", without ", unknown, " tasks of which none has run yet"),
    "."
  )
}

## Core hours as time on the clock, when no worker ever waits
time_in_words <- function(run, hours) {
  workers <- max(1, run$settings$workers)
  hours <- hours / (workers * run$cores_per_worker)
  paste0(in_words(hours), " hours on ", workers, if (workers == 1) " worker" else " workers")
}

in_words <- function(hours, about = "") {
  if (hours > 0 && hours < 0.05) "less than 0.1" else sprintf("%s%.1f", about, hours)
}

## After an estimate: what each study still needs, how long the batches take, and what the numbers
## are worth
report_estimate <- function(run) {
  if (length(run$studies) > 1) {
    expected <- hours_expected(run)
    study <- vapply(run$tasks, `[[`, "", "study")
    for (name in unique(study)) {
      message("  ", name, ": ", expected_in_words(run, expected[study == name]))
    }
  }
  longest <- longest_batches(run)
  if (length(longest) > 0) {
    message(
      "The longest batches, if you want to change `batch` in the plan before the full run:\n",
      paste0("  ", longest, collapse = "\n")
    )
  }
  message(
    "This is an estimate: a group may need more once its next datasets are back. ",
    "What ran is kept for the full run."
  )
}

## The tasks that need more and have the longest batches, at most `most` of them: a line for each
longest_batches <- function(run, most = 5) {
  needs_more <- vapply(run$tasks, function(task) length(datasets_missing(task, run$tasks)) > 0, NA)
  each <- vapply(run$tasks[needs_more], seconds_per_dataset, 1)
  batch <- vapply(run$tasks[needs_more], `[[`, 1, "batch")
  first <- utils::head(order(each * batch, decreasing = TRUE, na.last = NA), most)
  sprintf(
    "%s: %s per dataset, so a batch of %.0f takes %s",
    names(each)[first],
    vapply(each[first], seconds_in_words, ""),
    batch[first],
    vapply((each * batch)[first], seconds_in_words, "")
  )
}

seconds_in_words <- function(seconds) {
  if (seconds < 1) {
    "less than a second"
  } else if (seconds < 100) {
    sprintf("about %.0f seconds", seconds)
  } else if (seconds < 100 * 60) {
    sprintf("about %.0f minutes", seconds / 60)
  } else {
    sprintf("about %.1f hours", seconds / 3600)
  }
}
