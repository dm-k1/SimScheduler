## =====================================================================
##  What a run costs, and how far it is
## =====================================================================

report <- function(run) {
  states <- vapply(run$status, `[[`, "", "state")
  message(sprintf(
    "%d of %d groups done, %d set aside. Core hours: %.1f spent, about %.1f more expected.",
    sum(states == "done"),
    length(states),
    sum(startsWith(states, "set aside")),
    hours_spent(run),
    sum(hours_expected(run))
  ))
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
    core_hours = per_task(function(task) in_hours(run, sum(task$datasets$seconds)), 1)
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

## Per task: the datasets it lacks, times its median seconds per dataset. 0 while
## none is back, and for a task that is set aside.
hours_expected <- function(run, ids = names(run$tasks)) {
  vapply(
    run$tasks[ids],
    function(task) {
      aside <- startsWith(run$status[[task$group]]$state, "set aside")
      if (aside || nrow(task$datasets) == 0) {
        return(0)
      }
      in_hours(
        run,
        length(datasets_missing(task, run$tasks)) * stats::median(task$datasets$seconds)
      )
    },
    1
  )
}

in_hours <- function(run, seconds) seconds * run$cores_per_batch / 3600
