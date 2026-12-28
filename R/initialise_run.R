## =====================================================================
##  What do we run, and may we? A manager: load_scheduler.R starts it first
## =====================================================================

## Locks the studies, so that no other run changes them, and opens them: gives the run
initialise_run <- function(plan_files, settings) {
  locks <- list()
  ready <- FALSE
  on.exit(if (!ready) unlock_studies(locks))
  for (file in unique(lock_file(plan_files))) {
    locks[[file]] <- lock_study(file)
  }
  run <- new_run(plan_files, settings, locks)
  ready <- TRUE
  run
}

unlock_studies <- function(locks) {
  for (file in names(locks)) {
    unlock_study(file, locks[[file]])
  }
}

## Everything about a run, in an environment that changes as it goes. Each part is changed by one
## manager. track_tasks() adds the tasks and the status of their groups
new_run <- function(plan_files, settings, locks) {
  run <- new.env()
  run$seed <- settings$seed
  run$cores_per_worker <- settings$cores_per_worker
  run$settings <- settings
  run$locks <- locks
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
  run$in_batches <- list() # the datasets of each task that were in the queue
  run$new_batches <- list() # and the numbers of those batches
  run$over_budget <- FALSE
  run$to_save <- list() # batches waiting to be saved, by their task
  run$saved <- list() # when those of a task were last saved, and how many seconds it took
  run$reported <- Sys.time()
  run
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
