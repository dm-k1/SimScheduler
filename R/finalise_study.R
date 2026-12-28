## =====================================================================
##  What came out? A manager: load_scheduler.R starts it at the end of the run
## =====================================================================

## Every study of which all tasks are done gets its results and its tables
finalise_study <- function(run, progress) {
  for (study in run$studies) {
    if (all(progress$status[progress$study == study$name] == "done")) {
      save_finished(study$plan_file)
    }
  }
}

## The results are safe by then, so a mistake in
## summarise_study() is only a warning
save_finished <- function(plan_file) {
  opened <- open_study(plan_file)
  results <- results_of(opened)
  message(opened$name, ": all results in ", write_results(opened, results))
  if (!has_summary(opened)) {
    return(invisible())
  }
  tryCatch(
    {
      files <- save_tables(summarise_results(opened, results), opened$tables_folder)
      if (length(files) > 0) {
        message(opened$name, ": results tables in ", opened$tables_folder, ": ", toString(files))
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
