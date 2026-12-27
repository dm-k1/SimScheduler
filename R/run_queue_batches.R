## =====================================================================
##  The queue: hands its batches to free workers, and takes them back.
##  Everything about the run is in `run`, an environment that new_run() makes
## =====================================================================

work <- function(run) {
  budget <- run$settings$budget
  # before the workers start, so they inherit it. They find packages where this process does,
  # also after .libPaths()
  withr::local_envvar(
    c(one_thread_each(), R_LIBS = paste(.libPaths(), collapse = .Platform$path.sep))
  )
  pool <- start_workers(run$settings$workers, run$settings$log_folder, run$settings$max_minutes)
  on.exit(pool$stop(), add = TRUE)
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
      batch <- run$queue[[1]]
      run$queue <- run$queue[-1]
      run$running[[batch$id]] <- batch
      pool$start(batch)
    }
    if (length(run$running) == 0) {
      break
    }
    back <- pool$next_back()
    changed <- run$groups[[run$running[[back$id]]$group]]
    take_back(run, back)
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
  # set aside, or done: then this batch is only saved
  over <- function() !run$status[[batch$group]]$state %in% c("waiting", "running")

  if (!is.null(back$lost)) {
    batch$lost <- batch$lost + 1
    message(batch$id, ": lost, ", back$lost)
    if (batch$lost >= run$settings$max_lost && !over()) {
      set_aside(
        run,
        batch$group,
        paste0("a batch was lost ", batch$lost, " times, now: ", back$lost)
      )
    }
    if (!over()) {
      run$queue <- c(list(batch), run$queue)
    }
    return(invisible())
  }

  save_batch(
    c(back$result, master_seed = run$seed, seeds_made_with = seeds_made_with),
    batch$file
  )
  run$tasks[[batch$task]]$datasets <- rbind(run$tasks[[batch$task]]$datasets, back$result$datasets)
  failed <- length(failed_datasets(run$tasks[[batch$task]]))
  if (failed > run$settings$max_failed && !over()) {
    set_aside(run, batch$group, too_many_failed(run$tasks[batch$task]))
  }
  if (!over()) {
    next_step(run, batch$group)
  }
  # a table with every task takes a while to write, and some batches take no time
  if (
    is.null(run$progress_written) || difftime(Sys.time(), run$progress_written, units = "secs") > 5
  ) {
    write_progress(run)
    run$progress_written <- Sys.time()
  }
}
