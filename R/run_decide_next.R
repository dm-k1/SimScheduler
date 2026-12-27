## =====================================================================
##  What a group of tasks does next: it is done, it is set aside, or it needs more datasets,
##  which join the queue as batches
## =====================================================================

## What a group does now: called at the start, and when one of its batches is back.
## Its datasets come in rounds. When every task has those of the round, the group is measured,
## and it is done or the next round begins.
next_step <- function(run, group) {
  ids <- run$groups[[group]]
  failed <- vapply(run$tasks[ids], function(task) length(failed_datasets(task)), 1L)
  if (any(failed > run$settings$max_failed)) {
    return(set_aside(run, group, too_many_failed(run$tasks[ids])))
  }
  repeat {
    queue_missing(run, group)
    tasks <- lapply(run$tasks[ids], in_this_round)
    back <- vapply(tasks, function(task) length(datasets_missing(task, run$tasks)) == 0, NA)
    if (!all(back)) {
      if (!estimating(run)) {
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
## not precise enough, all methods need more, so these can join the queue now. The least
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
        queue_missing(run, group)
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
  drop_waiting(run, group)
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

## The other groups go on; this one's waiting batches do not
set_aside <- function(run, group, reason) {
  run$status[[group]]$state <- paste("set aside:", reason)
  drop_waiting(run, group)
  message(group, ": set aside, ", reason)
}

drop_waiting <- function(run, group) {
  run$queue <- Filter(function(batch) batch$group != group, run$queue)
}


## ---- New batches for the queue -----------------------------------------------------------

## The datasets the group's tasks lack, that are not in a batch already, join the queue
queue_missing <- function(run, group) {
  for (id in run$groups[[group]]) {
    task <- run$tasks[[id]]
    datasets <- setdiff(to_run_now(task, run), task$in_batches)
    if (length(datasets) == 0) {
      next
    }
    batches <- batches_of(run, id, datasets)
    run$tasks[[id]]$in_batches <- c(task$in_batches, datasets)
    run$tasks[[id]]$files <- c(task$files, vapply(batches, `[[`, "", "file"))
    run$queue <- c(run$queue, batches)
    run$status[[group]]$state <- "running"
  }
}

batches_of <- function(run, id, datasets) {
  task <- run$tasks[[id]]
  parts <- unname(split(datasets, ceiling(seq_along(datasets) / task$batch)))
  files <- free_files(task$folder, length(parts), task$files)
  Map(
    function(datasets, file) {
      list(
        id = file,
        task = id,
        group = task$group,
        file = file,
        lost = 0,
        work = list(
          fns = task$fns,
          arguments = task$arguments,
          datasets = datasets,
          seeds = dataset_seeds(run$seed, task$study, task$name, datasets)
        )
      )
    },
    parts,
    files,
    USE.NAMES = FALSE
  )
}
