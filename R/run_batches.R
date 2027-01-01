## =====================================================================
##  To the workers and back. A step of the line: load_scheduler.R starts it
##  after configure. It takes batches from the queue, in their order
## =====================================================================

## Hands batches to the free workers and waits until one is back, at most a few
## seconds: the others go on. While something is left to measure it does
## neither, because that can change what is needed and what it costs. Gives a
## list with
##   batch, result   the one that is back, if there is one
##   gave_up         list(group, task, reason, lost, batch) when a batch was
##                   lost too often. `lost`: why, the last time
##   on_their_way    the tasks of which other batches of this round wait or run
##   idle            TRUE: no worker had anything to do
run_batches <- function(run) {
  if (length(run$to_measure) > 0) {
    return(list(on_their_way = on_their_way(run), idle = FALSE))
  }
  # over the budget nothing new starts; what is running comes back. Not only
  # when more is needed: a fast dataset can take 0 seconds by the clock, and
  # with a budget of 0 it may not start either
  if (length(run$queue) > 0 && run$hours >= run$settings$budget) {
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

## Every free worker gets the next batch of the queue. The workers start with the first one
hand_out <- function(run) {
  if (length(run$queue) > 0) {
    start_pool(run)
  }
  while (length(run$queue) > 0 && length(run$running) < run$pool$size) {
    batch <- run$queue[[1]]
    run$queue <- run$queue[-1]
    batch$started <- Sys.time()
    run$running[[batch$id]] <- batch
    run$pool$start(batch)
  }
}

## The tasks of which a batch of this round waits or runs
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
        reason = reason,
        lost = back$lost,
        batch = batch
      )
    ))
  }
  run$queue <- c(list(batch), run$queue)
  NULL
}
