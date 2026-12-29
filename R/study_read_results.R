#' Read the results of a study
#'
#' `read_results()` gives every result so far, with a warning when some tasks do
#' not have all their datasets yet. `save_results()` writes them to
#' `results/per_dataset/<study>.csv` in the project folder: [run_plans()] does
#' that itself when a study is done. `summarise_plan()` gives them to the
#' study's own `summarise_study()`, which makes the results tables.
#'
#' How many datasets a task uses follows from the plan and what is saved, as in a run. So after a
#' change of the target, the results are those for the new target, with a warning when some of
#' their datasets have not run yet. A study's own function in `target_type` runs for this too.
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
#' `results/versions/<study>.txt` says with which versions of R and the packages each task
#' started: those that were loaded in your own R session, and those that the study's functions use
#' with `::`. A package that a function loads itself, with `library()` inside it, is not there. To
#' have it too, put `library()` at the top of the study's file.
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
read_results <- function(study) {
  results_of(tasks_so_far(open_study(plan_file_of(study))))
}

#' @rdname read_results
#' @export
save_results <- function(study) {
  opened <- open_study(plan_file_of(study))
  write_results(opened, results_of(tasks_so_far(opened)))
}

#' @rdname read_results
#' @export
summarise_plan <- function(study, ...) {
  opened <- open_study(plan_file_of(study))
  summarise_results(opened, results_of(tasks_so_far(opened)), ...)
}
