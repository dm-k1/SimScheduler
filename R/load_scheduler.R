## =====================================================================
##  Starts each manager of a run and passes its result on to the next. A manager
##  does not call another one: initialise_run(), track_tasks(),
##  repeat_saved(), create_batches(), save_batches(), report_progress() and
##  finalise_study()
## =====================================================================

## `arguments`: those of run_simulations(). Gives the progress table
schedule <- function(arguments) {
  if (identical(arguments$show, "nothing")) {
    return(suppressMessages(start_managers(arguments)))
  }
  start_managers(arguments)
}

start_managers <- function(arguments) {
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
run_managers <- function(study_files, settings) {
  run <- initialise_run(study_files, settings)
  on.exit(unlock_studies(run$locks))
  # before the locks are gone: after that another run can write the same files
  report_start(run)
  on.exit(report_stopped(run), add = TRUE, after = FALSE)
  withCallingHandlers(
    with_live_view(run, work(run)),
    interrupt = function(e) run$interrupted <- TRUE
  )
  progress <- report_end(run)
  finalise_study(run, progress)
}

## The same for a small copy, where a problem is an outcome. A warning about so
## few datasets, or about made-up numbers, says nothing. With the real functions
## it can take a while: then every group says that it is done
try_managers <- function(study_file, settings) {
  quiet <- if (settings$mode == "dry") suppressMessages else identity
  outcome <- tryCatch(
    suppressWarnings(quiet(run_managers(study_file, settings))),
    error = function(e) list(problem = condition_text(e))
  )
  lines <- outcome$problem %||% outcome$fine
  lines <- as_plain_text(unlist(strsplit(lines, "\n")))
  # nolint next: object_usage_linter. In the message.
  study <- study_name(study_file)
  # not cut into lines: summarise_results("...") is there to be copied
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
  report_progress(run)
  repeat_saved(run, needed)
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
