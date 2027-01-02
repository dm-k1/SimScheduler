## =====================================================================
##  What do we run, and may we? The first step: load_scheduler.R starts it
## =====================================================================

## Once per call of simulation(): gives the settings, with what their mode
## asks
initialise_settings <- function(arguments) {
  pick_mode(complete_arguments(arguments))
}

## For each run: locks its studies, so that no other run changes them, and opens
## them. A small copy has a folder of its own, so it also runs when the study
## itself is running. Gives the run. `studies`: from project_given_all()
initialise_run <- function(studies, settings) {
  asked_for <- studies
  if (settings$small) {
    studies <- lapply(
      studies,
      small_copy,
      settings$folder,
      settings$dry_replacements
    )
  }
  locks <- list()
  ready <- FALSE
  on.exit(if (!ready) unlock_studies(locks))
  for (file in vapply(studies, lock_file, "")) {
    locks[[file]] <- lock_study(file)
  }
  run <- new_run(studies, settings, locks)
  run$asked_for <- asked_for # what a small copy was made of
  ready <- TRUE
  run
}

## With the workers' settings in place: lists the tasks of the run, checks that
## their code belongs to what is saved, and measures that
initialise_tasks <- function(run) {
  list_tasks(run)
  if (any(vapply(run$tasks, function(task) has_batches(task$folder), NA))) {
    report_step(run, "Checking what is saved")
  }
  check_code(
    run,
    run$settings$stop_if_changed,
    run$settings$ignore_changed_code
  )
  lapply(run$studies, project_save)
  measure_saved(run)
}

## Everything about a run, in an environment that changes as it goes. Each part
## is changed by one step: see load_scheduler.R. initialise_tasks() adds the
## tasks and the status of their groups
new_run <- function(studies, settings, locks) {
  run <- new.env()
  run$seed <- settings$seed
  run$cores_per_worker <- settings$cores_per_worker
  run$settings <- settings
  run$locks <- locks
  run$studies <- lapply(studies, function(given) {
    report_step(run, paste("Loading study", given$name))
    open_study(given, seed = settings$seed)
  })
  for (opened in run$studies) {
    tell_taken(opened)
    check_seeds_made_with(opened)
  }
  names(run$studies) <- vapply(run$studies, `[[`, "", "folder")
  initialise_lists(run)
  run$full <- FALSE # see run_batch()
  run$to_save <- list() # batches waiting to be saved, by their task
  # when those of a task were last saved, and how many seconds it took
  run$saved <- list()
  # for the messages and the files in progress/
  run$id <- basename(tempfile("run"))
  run$started <- Sys.time()
  # of its own, so that the next run leaves the log of a crash alone
  run$log_folder <- file.path(
    run$studies[[1]]$logs_folder,
    format(run$started, "%Y-%m-%d_%H.%M.%S")
  )
  run
}

## Without an R file: what its functions use of the session goes along, and the
## user may not know it
tell_taken <- function(opened) {
  taken <- opened$simulation$taken
  if (length(taken) > 0) {
    # nolint next: object_usage_linter. In the message.
    taken <- taken_in_words(taken)
    cli::cli_inform("{opened$name}: taken from your session: {taken}")
  }
}

## The lists that the steps fill, and what belongs to them
initialise_lists <- function(run) {
  run$needed <- list() # what each task needs: see what_is_needed()
  run$changed <- character() # the tasks of which that is new
  run$to_measure <- list() # per group: see ask_to_measure()
  run$queue <- list() # batches waiting for a worker
  run$running <- list() # batches at a worker
  run$in_batches <- list() # the datasets of each task that were in the queue
  run$new_batches <- list() # and the numbers of those batches
  run$over_budget <- FALSE
  run$busy <- 0 # workers with a batch
  run$back <- list() # per task: how many batches came back, and the last when
}
