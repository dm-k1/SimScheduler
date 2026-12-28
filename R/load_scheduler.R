## =====================================================================
##  Starts each manager of a run and passes its result on to the next. A manager does not call
##  another one: initialise_run(), track_tasks(), create_batches(), save_batches(),
##  report_progress() and finalise_study()
## =====================================================================

## `settings`: the arguments of run_plans(), checked. Gives the progress table
run_studies <- function(plan_files, settings) {
  run <- initialise_run(plan_files, settings)
  on.exit(unlock_studies(run$locks))
  work(run)
  progress <- report_end(run)
  finalise_study(run, progress)
  progress
}

## What is needed is calculated, what is back is saved, and what is saved may change what is
## needed: until no worker has anything to do and everything is saved
work <- function(run) {
  # as long as there are workers, so that they inherit it
  withr::local_envvar(settings_for_workers())
  on.exit(if (!is.null(run$pool)) run$pool$stop(), add = TRUE)
  on.exit(save_all(run), add = TRUE)
  needed <- track_tasks(run)
  repeat {
    results <- create_batches(run, needed)
    saved <- save_batches(run, results)
    if (results$idle && length(saved) == 0) {
      break
    }
    needed <- track_tasks(run, saved, results$gave_up)
    report_progress(run)
  }
  if (run$over_budget) {
    track_stopped(run)
  }
}
