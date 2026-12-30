## =====================================================================
##  What do we run, and may we? A manager: load_scheduler.R starts it first
## =====================================================================

## Once per call of run_simulations(): gives the settings, with what their mode
## asks
initialise_settings <- function(arguments) {
  pick_mode(complete_arguments(arguments))
}

## For each run: locks its studies, so that no other run changes them, and opens
## them. A small copy is made first, so it also runs when the study itself is
## running. Gives the run
initialise_run <- function(study_files, settings) {
  asked_for <- study_files
  if (settings$small) {
    study_files <- copy_small(
      study_files,
      settings$folder,
      settings$replace,
      settings$datasets
    )
  }
  locks <- list()
  ready <- FALSE
  on.exit(if (!ready) unlock_studies(locks))
  for (file in unique(lock_file(study_files))) {
    locks[[file]] <- lock_study(file)
  }
  run <- new_run(study_files, settings, locks)
  run$asked_for <- asked_for # the file that a small copy was made of
  ready <- TRUE
  run
}

## Everything about a run, in an environment that changes as it goes. Each part
## is changed by one manager. track_tasks() adds the tasks and the status of
## their groups
new_run <- function(study_files, settings, locks) {
  run <- new.env()
  run$seed <- settings$seed
  run$cores_per_worker <- settings$cores_per_worker
  run$settings <- settings
  run$locks <- locks
  run$studies <- lapply(
    study_files,
    open_study,
    seed = settings$seed,
    retry_failed = settings$retry_failed
  )
  for (opened in run$studies) {
    check_seeds_made_with(opened)
  }
  names(run$studies) <- vapply(run$studies, `[[`, "", "folder")
  run$queue <- list() # batches waiting for a worker
  run$running <- list() # batches at a worker
  run$in_batches <- list() # the datasets of each task that were in the queue
  run$new_batches <- list() # and the numbers of those batches
  run$over_budget <- FALSE
  run$to_save <- list() # batches waiting to be saved, by their task
  # when those of a task were last saved, and how many seconds it took
  run$saved <- list()
  # for the messages and the files in progress/
  run$id <- basename(tempfile("run"))
  run$started <- Sys.time()
  run$reported <- run$started # the last summary
  run$busy <- 0 # workers with a batch
  run$back <- list() # per task: how many batches came back, and the last when
  run
}
