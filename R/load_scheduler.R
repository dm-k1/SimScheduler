## =====================================================================
##  Starts each step (a manager) of a run and passes its result on to the next. The steps
##  are one line, and the middle of it goes round:
##
##    initialise
##    repeat: track, configure, run, save, measure
##    finalise
##
##  The lists that they share, and who writes them:
##    tasks       initialise makes it, and then only track
##    needed      track
##    to_measure  track
##    queue       configure fills it, run takes from it
##
##  Datasets that run again go through the same configure and run, with lists of
##  their own: see partial_run.R
## =====================================================================

## `arguments`: those of run_simulations(). Gives the progress table
schedule <- function(arguments) {
  if (identical(arguments$progress, "nothing")) {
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
  # the last message is that it finished, also when `summarise` has an error
  tryCatch(
    finalise_study(run, progress),
    finally = report_finished(run)
  )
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

## The line of steps. It goes round until no worker has anything to do,
## everything is saved and nothing is left to measure
work <- function(run) {
  # as long as there are workers, so that they inherit it
  withr::local_envvar(settings_for_workers())
  on.exit(if (!is.null(run$pool)) run$pool$stop(), add = TRUE)
  on.exit(save_all(run), add = TRUE)
  initialise_tasks(run)
  report_progress(run)
  repeat_saved(run)
  back <- saved <- measured <- list()
  repeat {
    track_tasks(run, saved, measured, back$gave_up)
    report_progress(run)
    configure_batches(run)
    back <- run_batches(run)
    saved <- save_batches(run, back)
    measured <- measure_tasks(run)
    if (back$idle && length(saved) == 0) {
      break
    }
  }
  if (run$over_budget) {
    track_stopped(run)
  }
}
