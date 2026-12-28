## =====================================================================
##  The queue: makes the batches a group needs, with all their seeds, and hands them to free
##  workers, the longest first. load_scheduler.R says when
## =====================================================================

## ---- In the queue ------------------------------------------------------------------------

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
    run$tasks[[id]]$batches <- c(task$batches, vapply(batches, `[[`, 1L, "number"))
    run$queue <- c(run$queue, batches)
    run$status[[group]]$state <- "running"
  }
}

batches_of <- function(run, id, datasets) {
  task <- run$tasks[[id]]
  parts <- unname(split(datasets, ceiling(seq_along(datasets) / task$batch)))
  # the smallest numbers that no saved batch has, and none that is still to come
  numbers <- setdiff(seq_len(length(task$batches) + length(parts)), task$batches)
  Map(
    function(datasets, number) {
      seeds <- dataset_seeds(run$seed, task$study, task$name, datasets)
      list(
        id = file.path(task$folder, sprintf("batch_%03d", number)),
        task = id,
        group = task$group,
        number = number,
        lost = 0,
        work = list(
          fns = task$fns,
          arguments = task$arguments,
          datasets = datasets,
          seeds = seeds,
          analysis_seeds = analysis_seeds(seeds, task$arguments$method, datasets)
        )
      )
    },
    parts,
    utils::head(numbers, length(parts)),
    USE.NAMES = FALSE
  )
}

## A batch whose worker stopped waits again, before the others. When that happens too often its
## group is set aside
queue_lost <- function(run, batch, reason) {
  batch$lost <- batch$lost + 1
  message(batch$id, ": lost, ", reason)
  if (batch$lost >= run$settings$max_lost && !is_over(run, batch$group)) {
    set_aside(run, batch$group, paste0("a batch was lost ", batch$lost, " times, now: ", reason))
    drop_waiting(run, batch$group)
  }
  if (!is_over(run, batch$group)) {
    run$queue <- c(list(batch), run$queue)
  }
}

drop_waiting <- function(run, group) {
  run$queue <- Filter(function(batch) batch$group != group, run$queue)
}


## ---- To a worker -------------------------------------------------------------------------

## Every free worker gets a batch
hand_out <- function(run, pool) {
  while (length(run$queue) > 0 && length(run$running) < pool$size) {
    first <- first_to_start(run)
    batch <- run$queue[[first]]
    run$queue <- run$queue[-first]
    run$running[[batch$id]] <- batch
    pool$start(batch)
  }
}

## Which waiting batch starts now: the longest, so that no long one is left when the others are
## done. Of equal ones the first in the queue. What a group asked for early may turn out not to be
## needed, so it waits until the group's batches of this round have started
first_to_start <- function(run) {
  seconds <- expected_seconds(run, run$queue)
  group <- vapply(run$queue, `[[`, "", "group")
  early <- vapply(run$queue, asked_early, NA, run = run)
  seconds[early & group %in% group[!early]] <- -1
  which.max(seconds)
}

asked_early <- function(batch, run) {
  if (is.null(run$status[[batch$group]]$measured_early)) {
    return(FALSE)
  }
  this_round <- datasets_missing(in_this_round(run$tasks[[batch$task]]), run$tasks)
  !any(batch$work$datasets %in% this_round)
}
