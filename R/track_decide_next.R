## =====================================================================
##  What a group of tasks does next: it is done, it is set aside, or it needs
##  more datasets. With the setting `only_first_round` it stops after that round
## =====================================================================

## What a group does now. It leaves the group's state, and in `wanted` how many
## datasets each task must have. Its datasets come in rounds. When every task
## has those of the round, the group is measured: that is another step, so here
## it is only asked for, in `to_measure`. `new_round`: one has just begun
next_step <- function(run, group, new_round = FALSE) {
  tasks <- lapply(run$tasks[run$groups[[group]]], in_this_round)
  # each round again: what ran early can belong to this one
  most <- run$settings$max_failed_datasets
  failed <- lapply(tasks, failed_so_far, run$tasks)
  if (any(lengths(failed) > most)) {
    reasons <- too_many_failed(tasks, failed, most)
    return(set_aside(run, group, reasons[[1]], names(reasons), reasons))
  }
  back <- vapply(tasks, round_is_back, NA, run$tasks)
  if (!all(back)) {
    if (new_round) {
      tell_more(run, group, tasks)
    }
    return(wait_for_round(run, group, tasks, back))
  }
  if (!tasks[[1]]$target$measured) {
    return(finish(run, group))
  }
  ask_to_measure(run, group, names(tasks))
}

## `ids`: the tasks of the group to measure together. `early`: only some of
## them, before the round is back
ask_to_measure <- function(run, group, ids, early = FALSE) {
  run$to_measure[[group]] <- list(ids = ids, early = early)
}

## What a group does with its precision: it is done, it is set aside, or the
## next round begins. Gives TRUE when that began. `measured`: what
## measure_tasks() gives for it
use_measured <- function(run, group, measured) {
  now <- measured$now
  failed <- inherits(now, "error")
  tasks <- lapply(run$tasks[run$groups[[group]]], in_this_round)
  if (measured$early) {
    # with an error it may need the other methods too: then it waits for them
    if (!failed && now$precision > now$target) {
      ask_early(run, group, tasks, now$needed)
    }
    return(FALSE)
  }
  if (failed) {
    set_aside(run, group, condition_text(now))
    return(FALSE)
  }
  found <- c("precision", "target")
  run$status[[group]][found] <- now[found]
  if (now$precision <= now$target) {
    finish(run, group)
    return(FALSE)
  }
  begin_round(run, group, tasks, now$needed)
  TRUE
}

## `tasks`: with the datasets of the new round
tell_more <- function(run, group, tasks, why = "not precise enough yet") {
  more <- max(lengths(lapply(tasks, datasets_missing, run$tasks)))
  unit <- if (more == 1) "dataset" else "datasets"
  text <- sprintf(
    "%s, %d more %s%s",
    why,
    more,
    unit,
    if (length(tasks) > 1) " with each method" else ""
  )
  tell(run, group, "needs", text, paste(unit, "more"), more)
}

## `task`: with the datasets of this round only. `tasks`: all of them
round_is_back <- function(task, tasks) {
  length(datasets_missing(task, tasks)) == 0
}

## Something of this round is still to come. With `only_first_round` nothing
## starts early, and what is not in the first round never comes
wait_for_round <- function(run, group, tasks, back) {
  if (!run$settings$only_first_round) {
    return(start_early(run, group, tasks, back))
  }
  to_run <- lapply(run$tasks[run$groups[[group]]], to_run_now, run)
  if (all(lengths(to_run) == 0)) {
    run$status[[group]]$state <- "needs more"
    # of the others it is told when they are measured
    if (!tasks[[1]]$target$measured) {
      tell_more(run, group, tasks, "first batch is back")
    }
  }
}

## The next round of every task. What a method asked for early does not count:
## only what is saved decides how many datasets there are
begin_round <- function(run, group, tasks, needed) {
  for (id in run$groups[[group]]) {
    round <- in_batches(tasks[[id]], needed)
    run$tasks[[id]]$round <- round
    run$tasks[[id]]$wanted <- round
  }
  run$status[[group]]$measured_early <- NULL
}

## With `methods`: some have the datasets of this round, others not yet. When
## one of those is not precise enough, all methods need more, so these can run
## now: see use_measured(). The least precise method decides in the end, so this
## changes when a dataset runs and not how many there are.
start_early <- function(run, group, tasks, back) {
  if (is.na(tasks[[1]]$row$methods) || !tasks[[1]]$target$measured) {
    return(invisible())
  }
  method <- vapply(tasks, function(task) task$arguments[["method"]], "")
  measured <- run$status[[group]]$measured_early
  new <- setdiff(method, c(method[!back], measured))
  if (length(new) == 0) {
    return(invisible())
  }
  run$status[[group]]$measured_early <- c(measured, new)
  ask_to_measure(run, group, names(tasks)[method %in% new], early = TRUE)
}

## A task with the datasets of the present round only
in_this_round <- function(task) {
  task$wanted <- task$round
  task
}

## Every task of the group may already run what one method needs, and never less
## than before
ask_early <- function(run, group, tasks, needed) {
  for (id in run$groups[[group]]) {
    run$tasks[[id]]$wanted <- max(
      run$tasks[[id]]$wanted,
      in_batches(tasks[[id]], needed)
    )
  }
}

## `needed` datasets in whole batches, and at least one batch more than there
## are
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
  # methods share their datasets
  once <- !duplicated(vapply(tasks, `[[`, "", "name"))
  datasets <- sum(vapply(tasks[once], `[[`, 1, "wanted"))
  warned <- stats::na.omit(unlist(lapply(tasks, function(task) {
    task$datasets$warning
  })))
  with_warning <- if (length(warned) > 0) {
    paste0(
      "; ",
      length(warned),
      " with a warning, the first: ",
      sub("\n.*", "", warned[[1]])
    )
  }
  unit <- if (datasets == 1) "dataset" else "datasets"
  text <- sprintf(
    "done, %.0f %s%s%s",
    datasets,
    unit,
    if (tasks[[1]]$target$measured) ", precise enough" else "",
    with_warning %||% ""
  )
  # that it is precise enough is what "done" says
  note <- paste0(unit, with_warning)
  tell(run, group, "done", text, note, datasets)
}

## Of each task with too many: why, by its id, and the worst one first. With the
## first line of its first error, so it is clear at once what to look at.
## `failed`: the datasets of each task that count
too_many_failed <- function(tasks, failed, max_failed_datasets) {
  many <- lengths(failed)
  worst_first <- order(-many)
  over <- names(tasks)[worst_first[many[worst_first] > max_failed_datasets]]
  vapply(
    over,
    function(id) {
      datasets <- tasks[[id]]$datasets
      error <- datasets$error[match(min(failed[[id]]), datasets$dataset)]
      sprintf(
        "too many datasets failed, %d with max_failed_datasets = %s: %s",
        length(failed[[id]]),
        format(max_failed_datasets),
        sub("\n.*", "", error)
      )
    },
    ""
  )
}

## The other groups go on. What a method asked for early does not count.
## `because`: the tasks that caused it, empty when it is about all of them.
## `reasons`: why, for each of these
set_aside <- function(
  run,
  group,
  reason,
  because = character(),
  reasons = stats::setNames(rep(reason, length(because)), because)
) {
  ids <- run$groups[[group]]
  run$status[[group]]$state <- paste("set aside:", reason)
  for (id in ids) {
    run$tasks[[id]]$wanted <- run$tasks[[id]]$round
  }
  if (length(ids) == 1) {
    tell(run, group, "set aside", paste("set aside,", reason), note = reason)
    return(invisible())
  }
  if (length(because) > 0) {
    methods <- methods_in_words(run$tasks[because], length(ids))
    run$status[[group]]$each <- ifelse(
      ids %in% because,
      paste("set aside:", reasons[ids]),
      paste("set aside with", methods)
    )
    names(run$status[[group]]$each) <- ids
    text <- paste0("whole task set aside, because of ", methods, ": ", reason)
  } else {
    text <- paste("whole task set aside,", reason)
  }
  if (length(because) == 1) {
    # the dashboard has the method in the name, where it is not cut off
    note <- paste("whole task:", reason)
    tell(run, group, "set aside", text, note, about = because)
  } else {
    note <- sub(" set aside", "", text, fixed = TRUE)
    tell(run, group, "set aside", text, note)
  }
}

## "a", "a and b", "a and 3 others" or "every method". `all`: how many there are
methods_in_words <- function(tasks, all) {
  names <- vapply(tasks, function(task) task$arguments[["method"]], "")
  if (length(names) == all) {
    "every method"
  } else if (length(names) <= 2) {
    paste(names, collapse = " and ")
  } else {
    sprintf("%s and %d others", names[[1]], length(names) - 1)
  }
}

## What the progress table says of a task: with `methods`, which one it was
state_of <- function(run, id) {
  status <- run$status[[run$tasks[[id]]$group]]
  if (is.null(status$each)) status$state else status$each[[id]]
}

is_aside <- function(run, task) {
  startsWith(run$status[[task$group]]$state, "set aside")
}

## The datasets a task lacks and that may run. With `only_first_round` those of
## its first round (with a fixed number of datasets: one batch), however many it
## must have. A method that failed too often asks for no more before the round
## is back. Those early failures do not count yet, so nothing else would stop it
to_run_now <- function(task, run) {
  if (run$settings$only_first_round) {
    task$wanted <- min(task$wanted, task$target$first_round(task$row))
  }
  if (length(failed_datasets(task)) > run$settings$max_failed_datasets) {
    task <- in_this_round(task)
  }
  datasets_missing(task, run$tasks)
}

## Done or set aside, or with `only_first_round` all that it may do has run
is_over <- function(run, group) {
  !run$status[[group]]$state %in% c("waiting", "running")
}
