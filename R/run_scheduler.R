## =====================================================================
##  A run from start to finish: every mode of run_plans() ends up here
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
  check_code(run, settings$extra)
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

## Everything about a run, in an environment that the queue changes as it goes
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
  run$tasks <- do.call(c, unname(lapply(run$studies, `[[`, "tasks")))
  if (anyDuplicated(names(run$tasks))) {
    stop("Two plans have the same name", call. = FALSE)
  }
  group <- vapply(run$tasks, `[[`, "", "group")
  run$groups <- split(names(run$tasks), factor(group, unique(group)))
  run$status <- lapply(run$groups, function(ids) list(state = "waiting"))
  run$queue <- list() # batches waiting for a worker
  run$running <- list() # batches at a worker
  run$not_saved <- list() # batches that are back, by the folder of their task
  run$saved <- list() # when those of a folder were last saved, and how many seconds it took
  run
}
