#' Read the results of a study
#'
#' `read_results()` gives every result so far, with a warning when some tasks do
#' not have all their datasets yet. `save_results()` writes them to
#' `results/per_dataset/<study>.csv` in the project folder: [run_plans()] does
#' that itself when a study is done. `summarise_plan()` gives them to the
#' study's own `summarise_study()`, which makes the results tables.
#'
#' The file has a row per row that the analysis gave, with the master seed, `task` and
#' `dataset` (what [run_one()] needs), the arguments and the labels. Columns that hold tables
#' themselves are only in `read_results()`.
#'
#' When a study is done, [run_plans()] also saves what `summarise_study()` returns, as CSV files
#' in `results/tables/<study>/`: `<name>.csv` for each table of a list, or `table.csv` when it is
#' one table. So `results/` is all that someone else needs. Columns that hold lists stay out of
#' the files, and so does what is not a table, such as a plot. After a change in
#' `summarise_study()`, call `run_plans()` again: it makes the tables again and runs nothing
#' twice.
#'
#' @inheritParams run_one
#' @param ... What `summarise_study()` takes besides the results.
#' @returns `read_results()`: a data frame. `save_results()`: the name of the
#'   file. `summarise_plan()`: what `summarise_study()` returns.
#' @family results
#' @export
#' @examples
#' plan <- example_study()
#' run_plans(plan, workers = 0, budget = 1)
#' head(read_results(plan))
#' summarise_plan(plan)
read_results <- function(study) results_of(open_study(plan_file_of(study)))

#' @rdname read_results
#' @export
save_results <- function(study) {
  opened <- open_study(plan_file_of(study))
  write_results(opened, results_of(opened))
}

#' @rdname read_results
#' @export
summarise_plan <- function(study, ...) {
  opened <- open_study(plan_file_of(study))
  if (!has_summary(opened)) {
    stop("The study ", opened$name, " has no function summarise_study(results)", call. = FALSE)
  }
  summarise_results(opened, results_of(opened), ...)
}

## The results of every task, with a warning when some are not finished
results_of <- function(opened) {
  short <- sum(vapply(
    opened$tasks,
    function(task) length(datasets_missing(task, opened$tasks)) > 0,
    NA
  ))
  if (short > 0) {
    warning(short, " tasks do not have all their datasets yet", call. = FALSE)
  }
  dplyr::bind_rows(lapply(opened$tasks, results_of_task, opened$tasks))
}

## What run_plans() saves of a study that is done. The results are safe by then, so a mistake in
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

## The columns on how much to run stay out of it: they say nothing about a result
write_results <- function(opened, results) {
  first <- c("task", "dataset", names(for_results(opened$tasks[[1]]$row)))
  results <- results[setdiff(union(intersect(first, names(results)), names(results)), how_much)]
  results <- cbind(
    master_seed = rep(opened$seed, nrow(results)),
    results[!vapply(results, is.list, NA)]
  )
  write_whole(opened$results_file, function(partial) {
    utils::write.csv(results, partial, row.names = FALSE, na = "")
  })
  opened$results_file
}

has_summary <- function(opened) is.function(opened$functions$summarise_study)

## From a seed, for a study that draws random numbers here (a bootstrap)
summarise_results <- function(opened, results, ...) {
  from_seed(
    summary_seed(opened$seed, opened$name),
    opened$functions$summarise_study(results, ...)
  )
}
