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
  results <- lapply(run$tasks, function(task) {
    status <- run$status[[task$group]]
    data.frame(
      study = task$study,
      task = task$name,
      method = if (is.na(task$row$methods)) NA else task$arguments$method,
      group = sub("^[^/]*/", "", task$group),
      target_type = task$row$target_type,
      status = status$state,
      asked_for = task$wanted,
      still_needed = length(datasets_missing(task, run$tasks)),
      failed = length(failed_datasets(task)),
      precision = status$precision %||% NA,
      target = status$target %||% NA,
      core_hours = in_hours(run, sum(task$datasets$seconds))
    )
  })
  do.call(rbind, unname(results))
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
hours_expected <- function(run) {
  vapply(
    run$tasks,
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
