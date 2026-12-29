## =====================================================================
##  Starts each manager of a run and passes its result on to the next. A manager
##  does not call another one: initialise_run(), track_tasks(),
##  create_batches(), save_batches(), report_progress() and finalise_study()
## =====================================================================

## `arguments`: those of run_plans(). Gives the progress table
schedule <- function(arguments) {
  settings <- initialise_settings(arguments)
  outcomes <- lapply(
    settings$runs,
    if (settings$small) try_managers else run_managers,
    settings
  )
  if (settings$small) {
    check_outcomes(outcomes, settings)
  }
  do.call(rbind, lapply(outcomes, `[[`, "progress"))
}

## One run, from start to finish. Gives what finalise_study() gives
run_managers <- function(plan_files, settings) {
  run <- initialise_run(plan_files, settings)
  on.exit(unlock_studies(run$locks))
  work(run)
  progress <- report_end(run)
  finalise_study(run, progress)
}

## The same for a small copy, where a problem is an outcome. A warning about so
## few datasets, or about made-up numbers, says nothing. With the real functions
## it can take a while: then every group says that it is done
try_managers <- function(plan_file, settings) {
  quiet <- if (settings$mode == "dry") suppressMessages else identity
  outcome <- tryCatch(
    suppressWarnings(quiet(run_managers(plan_file, settings))),
    error = function(e) list(problem = condition_text(e))
  )
  lines <- outcome$problem %||% outcome$fine
  lines <- as_plain_text(unlist(strsplit(lines, "\n")))
  # nolint next: object_usage_linter. In the message.
  study <- sub("[.]csv$", "", basename(plan_file))
  # not cut into lines: summarise_plan("...") is there to be copied
  withr::with_options(
    list(cli.condition_width = Inf),
    cli::cli_inform(c(paste("{study}:", lines[1]), indented(lines[-1])))
  )
  outcome
}

## What is needed is calculated, what is back is saved, and what is saved may
## change what is needed: until no worker has anything to do and everything is
## saved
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
