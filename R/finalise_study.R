## =====================================================================
##  What came out? A manager: load_scheduler.R starts it at the end of the run
## =====================================================================

## Every study of which all tasks are done gets its results, its tables and its versions. Then the checks of the
## mode. Gives list(progress, found, replaced, fine)
finalise_study <- function(run, progress) {
  for (study in run$studies) {
    if (all(progress$status[progress$study == study$name] == "done")) {
      save_finished(study, results_in_run(run, study))
      tryCatch(
        save_versions(run$tasks[names(study$tasks)], study),
        error = function(e) {
          warning(
            study$name,
            ": its versions are not saved. ",
            rlang::cnd_message(e),
            call. = FALSE
          )
        }
      )
    }
  }
  if (length(run$settings$checks) == 0) {
    return(list(progress = progress))
  }
  found <- check_criteria(run, progress)
  functions <- run$studies[[1]]$functions
  stand_ins <- names(run$settings$replace)
  list(
    progress = progress,
    found = found,
    replaced = Filter(
      function(name) exists(name, functions, mode = "function"),
      stand_ins
    ),
    fine = checks_in_words(run, found)
  )
}

## The results are safe before the tables are made, so a mistake in summarise_study() is only a
## warning
save_finished <- function(opened, results) {
  message(opened$name, ": all results in ", write_results(opened, results))
  if (!has_summary(opened)) {
    return(invisible())
  }
  tryCatch(
    {
      files <- save_tables(
        summarise_results(opened, results),
        opened$tables_folder
      )
      if (length(files) > 0) {
        message(
          opened$name,
          ": results tables in ",
          opened$tables_folder,
          ": ",
          toString(files)
        )
      }
    },
    error = function(e) {
      warning(
        opened$name,
        ": all results are saved, but not the results tables. summarise_study(): ",
        rlang::cnd_message(e),
        "\nCorrect it and run again: no dataset runs twice.",
        call. = FALSE
      )
    }
  )
}
