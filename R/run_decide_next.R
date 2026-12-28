## =====================================================================
##  What a group of tasks does next: it is done, it is set aside, or it needs more datasets.
##  With the setting `only_first_round` it stops after that round. Nothing here touches the
##  queue: run_queue_batches.R does what is decided here
## =====================================================================

## What a group does now. For the queue it leaves its state, and in `wanted` how many datasets
## each task must have.
## Its datasets come in rounds. When every task has those of the round, the group is measured,
## and it is done or the next round begins.
next_step <- function(run, group) {
  ids <- run$groups[[group]]
  failed <- vapply(run$tasks[ids], function(task) length(failed_datasets(task)), 1L)
  too_many <- failed > run$settings$max_failed
  if (any(too_many)) {
    return(set_aside(run, group, too_many_failed(run$tasks[ids[too_many]])))
  }
  repeat {
    tasks <- lapply(run$tasks[ids], in_this_round)
    back <- vapply(tasks, function(task) length(datasets_missing(task, run$tasks)) == 0, NA)
    if (!all(back)) {
      if (!run$settings$only_first_round) {
        return(start_early(run, group, tasks, back))
      }
      if (all(lengths(lapply(run$tasks[ids], to_run_now, run)) == 0)) {
        run$status[[group]]$state <- "needs more"
        precision_so_far(run, group, tasks)
      }
      return(invisible())
    }
    if (tasks[[1]]$row$target_type == "count") {
      return(finish(run, group))
    }

    now <- tryCatch(measure(run, tasks), error = identity)
    if (inherits(now, "error")) {
      return(set_aside(run, group, rlang::cnd_message(now)))
    }
    run$status[[group]][c("precision", "target")] <- now[c("precision", "target")]
    if (now$precision <= now$target) {
      return(finish(run, group))
    }
    ask_more(run, group, tasks, now)
    for (id in ids) {
      run$tasks[[id]]$round <- run$tasks[[id]]$wanted
    }
    run$status[[group]]$measured_early <- NULL
    save_asked_for(run, tasks[[1]]$study_folder)
  }
}

## With `methods`: some have the datasets of this round, others not yet. When one of those is
## not precise enough, all methods need more, so these can run now. The least
## precise method decides in the end, so this changes when a dataset runs and not how many
## there are.
start_early <- function(run, group, tasks, back) {
  method <- vapply(tasks, function(task) task$arguments$method %||% "", "")
  measured <- run$status[[group]]$measured_early
  new <- setdiff(method, c(method[!back], measured))
  if (
    length(new) == 0 ||
      is.na(tasks[[1]]$row$methods) ||
      tasks[[1]]$row$target_type == "count"
  ) {
    return(invisible())
  }
  run$status[[group]]$measured_early <- c(measured, new)
  tryCatch(
    {
      now <- measure(run, tasks[method %in% new])
      if (now$precision > now$target) {
        ask_more(run, group, tasks, now)
      }
    },
    # it may need the other methods too: then it waits for them
    error = function(e) NULL
  )
  invisible()
}

## A task with the datasets of the present round only
in_this_round <- function(task) {
  task$wanted <- task$round
  task
}

## Every task of the group gets as many datasets as are needed, and never less than before
ask_more <- function(run, group, tasks, now) {
  for (id in run$groups[[group]]) {
    run$tasks[[id]]$wanted <- max(run$tasks[[id]]$wanted, in_batches(tasks[[id]], now$needed))
  }
}

## `needed` datasets in whole batches, and at least one batch more than there are
in_batches <- function(task, needed) {
  lacking <- needed - task$wanted
  task$wanted + task$batch * max(1, ceiling(lacking / task$batch))
}

finish <- function(run, group) {
  run$status[[group]]$state <- "done"
  for (id in run$groups[[group]]) {
    run$tasks[[id]]$wanted <- run$tasks[[id]]$round
  }
  tasks <- run$tasks[run$groups[[group]]]
  once <- !duplicated(vapply(tasks, `[[`, "", "name")) # methods share their datasets
  datasets <- sum(vapply(tasks[once], `[[`, 1, "wanted"))
  warned <- stats::na.omit(unlist(lapply(tasks, function(task) task$datasets$warning)))
  message(
    group,
    ": done, ",
    datasets,
    " datasets",
    if (length(warned) > 0) {
      c("; ", length(warned), " with a warning, the first: ", sub("\n.*", "", warned[[1]]))
    }
  )
}

## With the first line of the first error, so it is clear at once what to look at
too_many_failed <- function(tasks) {
  errors <- unlist(lapply(tasks, function(task) stats::na.omit(task$datasets$error)))
  paste0("too many datasets failed: ", sub("\n.*", "", errors[[1]]))
}

## The other groups go on
set_aside <- function(run, group, reason) {
  run$status[[group]]$state <- paste("set aside:", reason)
  message(group, ": set aside, ", reason)
}

## When only the first round runs, of a run that stopped in a later round: how precise what is
## there is. Not when it was measured just now
precision_so_far <- function(run, group, tasks) {
  if (!is.null(run$status[[group]]$precision) || tasks[[1]]$row$target_type == "count") {
    return(invisible())
  }
  now <- tryCatch(measure(run, tasks), error = function(e) NULL)
  run$status[[group]][c("precision", "target")] <- now[c("precision", "target")]
}

## The datasets a task lacks and that may run. With `only_first_round` those of its first round
## (with a fixed number of datasets: one batch), however many it was asked for
to_run_now <- function(task, run) {
  if (run$settings$only_first_round) {
    task$wanted <- min(task$wanted, first_round_of(task$row))
  }
  datasets_missing(task, run$tasks)
}

first_round_of <- function(row) {
  if (row$target_type == "count") min(row$batch, row$target) else row$first
}

## Done or set aside, or with `only_first_round` all that it may do has run
is_over <- function(run, group) !run$status[[group]]$state %in% c("waiting", "running")
