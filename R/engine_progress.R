## =====================================================================
##  What a run costs, and how far it is
## =====================================================================

report <- function(run) {
  states <- vapply(run$status, `[[`, "", "state")
  message(sprintf(
    "%d of %d groups done, %d set aside. Core hours: %s spent, %s",
    sum(states == "done"),
    length(states),
    sum(startsWith(states, "set aside")),
    in_words(hours_spent(run)),
    expected_in_words(run, hours_expected(run))
  ))
}

## After an estimate: what each study still needs, and what that number is worth
report_estimate <- function(run) {
  if (length(run$studies) > 1) {
    expected <- hours_expected(run)
    study <- vapply(run$tasks, `[[`, "", "study")
    for (name in unique(study)) {
      message("  ", name, ": ", expected_in_words(run, expected[study == name]))
    }
  }
  message(
    "This is an estimate: a group may need more once its next datasets are back. ",
    "What ran is kept for the full run."
  )
}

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
  hours <- hours / (workers * run$cores_per_batch)
  paste0(in_words(hours), " hours on ", workers, if (workers == 1) " worker" else " workers")
}

in_words <- function(hours, about = "") {
  if (hours > 0 && hours < 0.05) "less than 0.1" else sprintf("%s%.1f", about, hours)
}

progress_of <- function(run) {
  status <- run$status[vapply(run$tasks, `[[`, "", "group")]
  per_task <- function(value, type) unname(vapply(run$tasks, value, type))
  data.frame(
    study = per_task(function(task) task$study, ""),
    task = per_task(function(task) task$name, ""),
    method = per_task(
      function(task) if (is.na(task$row$methods)) NA_character_ else task$arguments$method,
      ""
    ),
    group = per_task(function(task) sub("^[^/]*/", "", task$group), ""),
    target_type = per_task(function(task) task$row$target_type, ""),
    status = unname(vapply(status, `[[`, "", "state")),
    asked_for = per_task(function(task) task$wanted, 1),
    still_needed = per_task(function(task) length(datasets_missing(task, run$tasks)), 1L),
    failed = per_task(function(task) length(failed_datasets(task)), 1L),
    warned = per_task(function(task) sum(!is.na(task$datasets$warning)), 1L),
    precision = unname(vapply(status, function(one) as.numeric(one$precision %||% NA), 1)),
    target = unname(vapply(status, function(one) as.numeric(one$target %||% NA), 1)),
    core_hours = per_task(function(task) in_hours(run, sum(task$datasets$seconds)), 1),
    core_hours_left = unname(hours_expected(run))
  )
}

write_progress <- function(run) {
  progress <- progress_of(run)
  for (study in run$studies) {
    write_whole(study$progress_file, function(partial) {
      utils::write.csv(progress[progress$study == study$name, ], partial, row.names = FALSE)
    })
  }
}

hours_spent <- function(run) {
  in_hours(run, sum(vapply(run$tasks, function(task) sum(task$datasets$seconds), 1)))
}

## Per task: the datasets it lacks, times its median seconds per dataset. NA while
## none is back, 0 for a task that is set aside. `now`: only what this run may run
hours_expected <- function(run, ids = names(run$tasks), now = FALSE) {
  vapply(
    run$tasks[ids],
    function(task) {
      aside <- startsWith(run$status[[task$group]]$state, "set aside")
      missing <- if (now) to_run_now(task, run) else datasets_missing(task, run$tasks)
      if (aside || length(missing) == 0) {
        return(0)
      }
      if (nrow(task$datasets) == 0) {
        return(NA_real_)
      }
      in_hours(run, length(missing) * stats::median(task$datasets$seconds))
    },
    1
  )
}

in_hours <- function(run, seconds) seconds * run$cores_per_batch / 3600
