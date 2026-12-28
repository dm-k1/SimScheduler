## =====================================================================
##  Arranges all steps of a run, from start to finish: every mode of run_plans() ends up here.
##  What a step does is in the run_ files. Everything about the run is in `run`
## =====================================================================

## `settings`: the arguments of run_plans(), checked. Gives the progress table
run_studies <- function(plan_files, settings) {
  locks <- list()
  on.exit(
    for (file in names(locks)) {
      unlock_study(file, locks[[file]])
    },
    add = TRUE
  )
  for (file in unique(lock_file(plan_files))) {
    locks[[file]] <- lock_study(file)
  }
  run <- new_run(plan_files, settings)
  run$locks <- locks
  track_tasks(run, settings$extra)
  for (study in run$studies) {
    save_asked_for(run, study$folder)
  }
  for (group in names(run$groups)) {
    go_on(run, group)
  }
  if (length(run$queue) > 0) {
    work(run)
  }
  write_progress(run)
  report(run)
  if (run$settings$only_first_round) {
    report_estimate(run)
  }
  progress <- progress_of(run)
  for (study in run$studies) {
    if (all(progress$status[progress$study == study$name] == "done")) {
      save_finished(study$plan_file)
    }
  }
  progress
}

## The files to run; a plan that is a data frame becomes one first
plan_files_of <- function(plans, study) {
  if (!has_data_frame(plans)) {
    if (length(plans) == 0) {
      stop("Give at least one plan", call. = FALSE)
    }
    return(vapply(unlist(plans), plan_file_of, "", USE.NAMES = FALSE))
  }
  if (length(plans) > 1 || is.null(study) || !file.exists(study)) {
    stop("A plan that is a data frame runs alone, with its R file in `study`", call. = FALSE)
  }
  name <- sub("[.]R$", ".csv", basename(study))
  write_plan(plans[[1]], file.path(dirname(dirname(study)), "plan", name))
}

has_data_frame <- function(plans) any(vapply(plans, is.data.frame, NA))

## Everything about a run, in an environment that changes as it goes. Its tasks, groups and their
## status come from track_tasks()
new_run <- function(plan_files, settings) {
  run <- new.env()
  run$seed <- settings$seed
  run$cores_per_worker <- settings$cores_per_worker
  run$settings <- settings
  run$studies <- lapply(
    plan_files,
    open_study,
    seed = settings$seed,
    retry_failed = settings$retry_failed,
    to_run = TRUE
  )
  for (study in run$studies) {
    check_seeds_made_with(study)
  }
  names(run$studies) <- vapply(run$studies, `[[`, "", "folder")
  run$queue <- list() # batches waiting for a worker
  run$running <- list() # batches at a worker
  run$not_saved <- list() # batches that are back, by the folder of their task
  run$saved <- list() # when those of a folder were last saved, and how many seconds it took
  run
}


## ---- The loop ----------------------------------------------------------------------------

## The loop: hand out batches, wait until one is back, and take the next step with it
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
    hand_out(run, pool)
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

## A batch is back: keep it to be saved, add its datasets to its task, and let the group go on
take_back <- function(run, back) {
  batch <- run$running[[back$id]]
  run$running[[back$id]] <- NULL
  if (!is.null(back$lost)) {
    return(queue_lost(run, batch, back$lost))
  }
  keep_result(run, batch, back$result)
  add_datasets(run, batch$task, back$result$datasets)
  # of a group that is done or set aside, a batch is only saved
  if (!is_over(run, batch$group)) {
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

## At the start, and when a batch of the group is back: decide what the group does, and do it
go_on <- function(run, group) {
  next_step(run, group)
  if (is_over(run, group)) drop_waiting(run, group) else queue_missing(run, group)
}
