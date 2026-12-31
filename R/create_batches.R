## =====================================================================
##  Who calculates what, and when? A manager: load_scheduler.R starts it with
##  what is needed. It has the queue of batches that wait for a worker
## =====================================================================

## `needed`: what track_tasks() gives. Hands batches to the free workers and
## waits until one is back, at most a few seconds: the others go on. Gives a
## list with batch, result the one that is back, if there is one gave_up
## list(group, task, reason) when a batch was lost too often on_their_way the tasks of
## which other batches of this round wait or run idle TRUE: no worker had
## anything to do
create_batches <- function(run, needed) {
  queue_needed(run, needed$tasks)
  # over the budget nothing new starts; what is running comes back. Not only
  # when more is needed: a fast dataset can take 0 seconds by the clock, and
  # with a budget of 0 it may not start either
  if (length(run$queue) > 0 && needed$hours >= run$settings$budget) {
    run$over_budget <- TRUE
  }
  if (run$over_budget) {
    run$queue <- list()
  }
  hand_out(run)
  run$busy <- length(run$running)
  if (length(run$running) == 0) {
    return(list(idle = TRUE))
  }
  # not longer than until the files in progress/ are written again
  back <- run$pool$next_back(max(
    0.1,
    min(seconds_per_write, seconds_until_summary(run))
  ))
  c(
    if (!is.null(back)) take_back(run, back),
    list(on_their_way = on_their_way(run), idle = FALSE)
  )
}


## ---- Waiting for a worker ---------------------------------------------------

## The datasets that are not in a batch already join the queue. Batches of a
## group that is done or set aside leave it
queue_needed <- function(run, tasks) {
  run$needed[names(tasks)] <- tasks
  over <- names(Filter(function(task) task$over, tasks))
  run$queue <- Filter(function(batch) !batch$task %in% over, run$queue)
  for (id in names(tasks)) {
    datasets <- setdiff(tasks[[id]]$datasets, run$in_batches[[id]])
    if (length(datasets) > 0) {
      run$in_batches[[id]] <- c(run$in_batches[[id]], datasets)
      run$queue <- c(run$queue, batches_of(run, id, datasets))
    }
  }
}

batches_of <- function(run, id, datasets) {
  task <- run$tasks[[id]]
  # a smoke test has batches of given sizes, for all its datasets at once
  batch <- if (is.null(task$batch_sizes)) {
    ceiling(seq_along(datasets) / task$batch)
  } else {
    rep(seq_along(task$batch_sizes), task$batch_sizes)
  }
  parts <- unname(split(datasets, batch))
  # the smallest numbers that no saved batch has, and none that is still to come
  taken <- c(task$batches, run$new_batches[[id]])
  numbers <- setdiff(seq_len(length(taken) + length(parts)), taken)
  numbers <- utils::head(numbers, length(parts))
  run$new_batches[[id]] <- c(run$new_batches[[id]], numbers)
  Map(
    function(datasets, number) {
      list(
        id = file.path(task$folder, sprintf("batch_%03d", number)),
        task = id,
        number = number,
        lost = 0,
        work = work_of(run, id, datasets)
      )
    },
    parts,
    numbers,
    USE.NAMES = FALSE
  )
}

## What a worker gets for these datasets of a task: run_batch()'s arguments
work_of <- function(run, id, datasets) {
  task <- run$tasks[[id]]
  seeds <- dataset_seeds(run$seed, task$study, task$name, datasets)
  list(
    fns = task$fns,
    arguments = task$arguments,
    datasets = datasets,
    seeds = seeds,
    analysis_seeds = analysis_seeds(
      seeds,
      task$arguments[["method"]],
      datasets
    ),
    taken = task$taken
  )
}


## ---- To a worker and back ---------------------------------------------------

## Once per run, when there is something to do
start_pool <- function(run) {
  if (is.null(run$pool)) {
    run$pool <- start_workers(
      run$settings$workers,
      run$settings$log_folder,
      run$settings$max_minutes,
      run$settings$cores_per_worker
    )
  }
}

## Every free worker gets a batch. The workers start with the first one
hand_out <- function(run) {
  if (length(run$queue) > 0) {
    start_pool(run)
  }
  while (length(run$queue) > 0 && length(run$running) < run$pool$size) {
    first <- first_to_start(run)
    batch <- run$queue[[first]]
    run$queue <- run$queue[-first]
    batch$started <- Sys.time()
    run$running[[batch$id]] <- batch
    run$pool$start(batch)
  }
}

## Which waiting batch starts now: the longest, so that no long one is left when
## the others are done. What is not known yet goes before the rest. Of equal
## ones the first in the queue. What a group asked for early may turn out not to
## be needed, so it waits until the group's batches of this round have started
first_to_start <- function(run) {
  seconds <- vapply(run$queue, expected_seconds, 1, run = run)
  group <- vapply(run$queue, function(batch) run$tasks[[batch$task]]$group, "")
  early <- vapply(run$queue, asked_early, NA, run = run)
  seconds[early & group %in% group[!early]] <- -1
  which.max(seconds)
}

## Inf while no dataset of its task is back
expected_seconds <- function(batch, run) {
  each <- run$needed[[batch$task]]$seconds
  if (is.na(each)) Inf else length(batch$work$datasets) * each
}

asked_early <- function(batch, run) {
  this_round <- run$needed[[batch$task]]$this_round
  !is.null(this_round) && !any(batch$work$datasets %in% this_round)
}

on_their_way <- function(run) {
  batches <- Filter(
    function(batch) !asked_early(batch, run),
    c(run$queue, run$running)
  )
  unique(vapply(unname(batches), `[[`, "", "task"))
}

## A batch whose worker stopped waits again, before the others, until that
## happened too often
take_back <- function(run, back) {
  batch <- run$running[[back$id]]
  run$running[[back$id]] <- NULL
  if (is.null(back$lost)) {
    run$back[[batch$task]] <- list(
      count = (run$back[[batch$task]]$count %||% 0) + 1,
      at = Sys.time()
    )
    return(list(batch = batch, result = back$result))
  }
  batch$lost <- batch$lost + 1
  tell(
    run,
    sprintf("%s/batch_%03d", batch$task, batch$number),
    "lost",
    paste("lost,", back$lost),
    note = back$lost
  )
  if (run$needed[[batch$task]]$over) {
    return(NULL)
  }
  if (batch$lost >= run$settings$max_lost) {
    reason <- paste0(
      "a batch was lost ",
      batch$lost,
      " times, now: ",
      back$lost
    )
    return(list(
      gave_up = list(
        group = run$tasks[[batch$task]]$group,
        task = batch$task,
        reason = reason
      )
    ))
  }
  run$queue <- c(list(batch), run$queue)
  NULL
}
