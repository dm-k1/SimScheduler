## =====================================================================
##  What does each task still need? A step of the line: load_scheduler.R starts
##  it each time round. Only track changes the list of tasks and the status of
##  their groups
## =====================================================================

## `saved`: the datasets that were saved just now, per task. `measured`: what
## measure_tasks() gives. `gave_up`: a batch that was lost too often, list(group,
## task, reason). `changed`: other groups to look at; at the start all of them.
## A task has only what is saved. So when it has all of its round, that is in
## its file and can be measured. Leaves in `to_measure` what must be measured
## now, and the rest in `needed`: see what_is_needed()
track_tasks <- function(
  run,
  saved = NULL,
  measured = NULL,
  gave_up = NULL,
  changed = character()
) {
  run$to_measure <- list()
  # before what is saved now: it was measured without that
  new_round <- names(measured)[vapply(
    names(measured),
    function(group) use_measured(run, group, measured[[group]]),
    NA
  )]
  for (id in names(saved)) {
    add_datasets(run, id, saved[[id]])
    tell_failed(run, id, saved[[id]]$error)
  }
  with_saved <- vapply(run$tasks[names(saved)], `[[`, "", "group")
  changed <- unique(c(changed, names(measured), with_saved))
  if (!is.null(gave_up) && !is_over(run, gave_up$group)) {
    set_aside(run, gave_up$group, gave_up$reason, gave_up$task)
    changed <- union(changed, gave_up$group)
  }
  for (group in changed) {
    if (!is_over(run, group)) {
      next_step(run, group, new_round = group %in% new_round)
    }
  }
  what_is_needed(run, changed)
}

## `errors`: of the datasets that were saved just now, NA for one that is fine
tell_failed <- function(run, id, errors) {
  errors <- errors[!is.na(errors)]
  if (length(errors) > 0) {
    datasets <- if (length(errors) == 1) "dataset" else "datasets"
    first <- sub("\n.*", "", errors[[1]])
    text <- sprintf("%d %s failed: %s", length(errors), datasets, first)
    note <- paste0(datasets, ": ", first)
    tell(run, id, "failed", text, note, length(errors))
  }
}

## Writes in `needed` what each task of the changed groups needs now:
##   datasets     the ones it lacks and that may run, also those that a worker
##                already has
##   early        which of these were asked for before this round is back
##   seconds      per dataset, NA while none is back
##   over         its group is done or set aside: nothing of it has to start
## and in `hours` the core hours of the whole run, spent and still expected.
## `changed` has the tasks that configure must look at
what_is_needed <- function(run, changed) {
  ids <- unlist(run$groups[changed], use.names = FALSE)
  if (length(ids) == 0) {
    return(invisible())
  }
  run$hours_left[ids] <- hours_to_run_now(run, ids)
  run$hours <- hours_spent(run) + sum(run$hours_left, na.rm = TRUE)
  run$needed[ids] <- lapply(run$tasks[ids], function(task) {
    over <- is_over(run, task$group)
    datasets <- if (!over) to_run_now(task, run)
    if (length(datasets) > 0) {
      run$status[[task$group]]$state <- "running"
    }
    asked_early <- !is.null(run$status[[task$group]]$measured_early)
    list(
      datasets = datasets,
      early = if (asked_early) {
        setdiff(datasets, datasets_missing(in_this_round(task), run$tasks))
      },
      seconds = seconds_per_dataset(task),
      over = over
    )
  })
  run$changed <- union(run$changed, ids)
  invisible()
}

## The budget was not enough for these
track_stopped <- function(run) {
  cli::cli_inform(
    "Stopped: more than the budget of {run$settings$budget} core hours is needed."
  )
  for (group in names(run$groups)) {
    if (run$status[[group]]$state == "running") {
      run$status[[group]]$state <- "stopped"
    }
  }
}

## The tasks of a study that is read, each with the datasets of the round it has
## got to. That follows from what is saved: the same decisions as in a run, and
## nothing is calculated
tasks_so_far <- function(opened) {
  run <- new.env()
  run$seed <- opened$seed
  # what is saved is read, however many failed
  opened$tasks <- lapply(
    opened$tasks,
    utils::modifyList,
    list(max_failed = Inf)
  )
  run$studies <- stats::setNames(list(opened), opened$folder)
  run$settings <- list(only_first_round = TRUE)
  run$cores_per_worker <- 1
  list_tasks(run)
  suppressMessages(measure_saved(run))
  for (group in names(run$groups)) {
    state <- run$status[[group]]$state
    if (startsWith(state, "set aside")) {
      # nolint next: object_usage_linter. In the message.
      why <- sub("^set aside: ", "", state)
      cli::cli_warn(
        "{group}: its precision cannot be measured, so there may be more datasets than these. {why}"
      )
    }
  }
  lapply(run$tasks, in_this_round)
}
