## =====================================================================
##  The queue: makes the batches a group needs, with a seed for each dataset, hands them to free
##  workers, and takes them back.
##  Everything about the run is in `run`, an environment that new_run() makes
## =====================================================================

work <- function(run) {
  budget <- run$settings$budget
  # before the workers start, so they inherit it. They find packages where this process does,
  # also after .libPaths()
  withr::local_envvar(
    c(one_thread_each(), R_LIBS = paste(.libPaths(), collapse = .Platform$path.sep))
  )
  pool <- start_workers(
    run$settings$workers,
    run$settings$log_folder,
    run$settings$max_minutes,
    run$settings$cores_per_worker
  )
  on.exit(pool$stop(), add = TRUE)
  on.exit(save_all(run), add = TRUE)
  last_report <- Sys.time()
  over <- FALSE
  expected <- hours_to_run_now(run)
  repeat {
    over <- over || hours_spent(run) + sum(expected, na.rm = TRUE) > budget
    # nothing new starts; what is running comes back
    if (over) {
      run$queue <- list()
    }
    while (length(run$queue) > 0 && length(run$running) < pool$size) {
      first <- first_to_start(run)
      batch <- run$queue[[first]]
      run$queue <- run$queue[-first]
      run$running[[batch$id]] <- batch
      pool$start(batch)
    }
    if (length(run$running) == 0) {
      break
    }
    back <- pool$next_back(function() {
      keep_locks(run)
      save_what_is_due(run)
    })
    keep_locks(run)
    changed <- run$groups[[run$running[[back$id]]$group]]
    take_back(run, back)
    save_what_is_due(run)
    expected[changed] <- hours_to_run_now(run, changed)
    if (difftime(Sys.time(), last_report, units = "mins") > 10) {
      report(run)
      last_report <- Sys.time()
    }
  }
  if (over) {
    message("Stopped: more than the budget of ", budget, " core hours is needed.")
    for (group in names(run$groups)) {
      if (run$status[[group]]$state == "running") run$status[[group]]$state <- "stopped"
    }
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

## The settings for linear algebra on one thread: a thread per core in every worker overloads the
## machine. A value set from outside is kept.
one_thread_each <- function() {
  threads <- c(
    OPENBLAS_NUM_THREADS = "1",
    OMP_NUM_THREADS = "1",
    MKL_NUM_THREADS = "1",
    VECLIB_MAXIMUM_THREADS = "1" # macOS
  )
  threads[!nzchar(Sys.getenv(names(threads)))]
}

## A batch is back: save it, and if it was its group's last, take the next step
take_back <- function(run, back) {
  batch <- run$running[[back$id]]
  run$running[[back$id]] <- NULL
  # then this batch is only saved
  over <- function() is_over(run, batch$group)

  if (!is.null(back$lost)) {
    batch$lost <- batch$lost + 1
    message(batch$id, ": lost, ", back$lost)
    if (batch$lost >= run$settings$max_lost && !over()) {
      set_aside(
        run,
        batch$group,
        paste0("a batch was lost ", batch$lost, " times, now: ", back$lost)
      )
      drop_waiting(run, batch$group)
    }
    if (!over()) {
      run$queue <- c(list(batch), run$queue)
    }
    return(invisible())
  }

  folder <- run$tasks[[batch$task]]$folder
  run$not_saved[[folder]][[as.character(batch$number)]] <-
    c(back$result, master_seed = run$seed, seeds_made_with = seeds_made_with)
  run$tasks[[batch$task]]$datasets <- rbind(run$tasks[[batch$task]]$datasets, back$result$datasets)
  if (!over()) {
    go_on(run, batch$group)
  }
  # a table with every task takes a while to write, and some batches take no time
  if (
    is.null(run$progress_written) || difftime(Sys.time(), run$progress_written, units = "secs") > 5
  ) {
    write_progress(run)
    run$progress_written <- Sys.time()
  }
}


## ---- The batches of a group --------------------------------------------------------------

## At the start, and when a batch of the group is back: decide what the group does, and do it
go_on <- function(run, group) {
  next_step(run, group)
  if (is_over(run, group)) drop_waiting(run, group) else queue_missing(run, group)
}

## Done or set aside, or with `only_first_round` all that it may do has run
is_over <- function(run, group) !run$status[[group]]$state %in% c("waiting", "running")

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
          seeds = dataset_seeds(run$seed, task$study, task$name, datasets)
        )
      )
    },
    parts,
    utils::head(numbers, length(parts)),
    USE.NAMES = FALSE
  )
}

drop_waiting <- function(run, group) {
  run$queue <- Filter(function(batch) batch$group != group, run$queue)
}
