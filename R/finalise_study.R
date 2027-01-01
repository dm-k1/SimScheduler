## =====================================================================
##  What came out? A step: load_scheduler.R starts it at the end of the run
## =====================================================================

## Every study of which all tasks are done gets its results, its tables and its
## versions. Then the checks of the mode. Gives list(progress, found, replaced,
## fine)
finalise_study <- function(run, progress) {
  for (opened in run$studies) {
    if (all(progress$status[progress$study == opened$name] == "done")) {
      save_finished(opened, results_in_run(run, opened))
      tryCatch(
        {
          save_versions(run$tasks[names(opened$tasks)], opened)
          save_plan(opened)
        },
        error = function(e) {
          cli::cli_warn(
            "{opened$name}: its versions and plan are not all saved. {condition_text(e)}"
          )
        }
      )
    } else if (has_result_files(opened)) {
      cli::cli_warn(
        "{opened$name}: not done, so its files in {.file {opened$results_folder}} are still those of an earlier run."
      )
    }
  }
  if (length(run$settings$checks) == 0) {
    return(list(progress = progress))
  }
  found <- check_criteria(run, progress)
  functions <- run$studies[[1]]$simulation$functions
  stand_ins <- names(run$settings$dry_replacements)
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

## The results are safe before the tables are made, so a mistake in
## its function `summarise` is only a warning
save_finished <- function(opened, results) {
  # nolint next: object_usage_linter. In the message.
  file <- write_results(opened, results)
  cli::cli_inform("{opened$name}: all results in {.file {file}}")
  tell_about_failed(opened, results)
  if (!has_summary(opened)) {
    return(invisible())
  }
  tryCatch(
    {
      files <- save_tables(
        make_tables(opened, results),
        opened$tables_folder
      )
      if (length(files) > 0) {
        cli::cli_inform(
          "{opened$name}: results tables in {.file {opened$tables_folder}}: {files}"
        )
      }
    },
    error = function(e) {
      cli::cli_warn(c(
        "{opened$name}: all results are saved, but not the results tables. summarise: {condition_text(e)}",
        i = "Correct it and run again: no dataset runs twice."
      ))
    }
  )
}
