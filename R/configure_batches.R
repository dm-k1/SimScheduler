## =====================================================================
##  Which batches, and with which seeds? A step of the line: load_scheduler.R
##  starts it after track. It fills the queue, and run takes from it
## =====================================================================

## The datasets that are not in a batch already join the queue. Batches of a
## group that is done or set aside leave it. Then the whole queue is sorted
configure_batches <- function(run) {
  needed <- run$needed[run$changed]
  run$changed <- character()
  over <- names(Filter(function(task) task$over, needed))
  run$queue <- Filter(function(batch) !batch$task %in% over, run$queue)
  for (id in names(needed)) {
    new <- setdiff(needed[[id]]$datasets, run$in_batches[[id]])
    run$in_batches[[id]] <- c(run$in_batches[[id]], new)
    early <- new %in% needed[[id]]$early
    # not mixed: the early ones wait, and the others must not wait with them
    for (datasets in list(new[!early], new[early])) {
      if (length(datasets) > 0) {
        run$queue <- c(run$queue, batches_of(run, id, datasets))
      }
    }
  }
  run$queue <- sort_queue(run)
}

## `datasets`: of one kind, asked for early or not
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
    taken = task$taken,
    full = run$full
  )
}


## ---- The order --------------------------------------------------------------

## The first one goes to a worker first:
##   1. a batch of every task without a time, when none of it is at a worker
##   2. the rest of the first datasets, of groups without a precision yet. A
##      fixed number of datasets has no precision, so it is not in this line
##   3. all others
##   4. what was asked for early, while the group has batches of this round in
##      the queue. It may turn out not to be needed
## Within these the longest batch goes first, so that no long one is left when
## the others are done. One without a time counts as the longest. Of equal ones
## the first in the queue. The order never changes the results
sort_queue <- function(run) {
  queue <- run$queue
  if (length(queue) < 2) {
    return(queue)
  }
  id <- vapply(queue, `[[`, "", "task")
  group <- vapply(run$tasks[id], `[[`, "", "group")

  each <- vapply(run$needed[id], `[[`, 1, "seconds")
  seconds <- each * vapply(queue, function(one) length(one$work$datasets), 1L)
  seconds[is.na(seconds)] <- Inf

  early <- vapply(queue, asked_early, NA, run = run)
  waits <- early & group %in% group[!early]

  at_worker <- vapply(run$running, `[[`, "", "task")
  no_time <- which(is.na(each) & !waits & !id %in% at_worker)
  one_each <- no_time[!duplicated(id[no_time])]
  first_datasets <- vapply(run$tasks[id], has_no_precision, NA, run = run)

  line <- ifelse(first_datasets, 2, 3)
  line[one_each] <- 1
  line[waits] <- 4
  queue[order(line, -seconds)]
}

## Its group will be measured, and was not yet
has_no_precision <- function(task, run) {
  task$target$measured && is.null(run$status[[task$group]]$precision)
}

## Nothing in the batch is needed in this round. Looked up each time: when the
## next round begins, it is no longer early
asked_early <- function(batch, run) {
  needed <- run$needed[[batch$task]]
  this_round <- setdiff(needed$datasets, needed$early)
  !any(batch$work$datasets %in% this_round)
}
