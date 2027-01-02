#' Read the results of a study
#'
#' `read_results()` gives every result so far, with a warning when some settings do
#' not have all their datasets yet. `save_results()` writes them to
#' `results/per_dataset/<study>.csv` in the project folder: [simulation()]
#' does that itself when a study is done. `summarise_results()` gives them to
#' the study's own function `summarise`, which makes the results tables.
#'
#' How many datasets a setting uses follows from the study and what is saved, as in
#' a run. So after a change of the target, the results are those for the new
#' target, with a warning when some of their datasets have not run yet. A
#' study's own measure runs for this too.
#'
#' You get a warning when the code of the study has changed since its batches
#' were saved, because the results are those of the old code. What is compared
#' is in the help of [simulation()], without its `stop_if_changed`. The files in
#' `results/` cannot warn you: they are of the last time that the study was
#' done.
#'
#' A dataset that failed is a row without results, and the column `error` says
#' why. With `methods`, the other methods have their results of it. Datasets
#' that ran early and were not needed are not there. See [studies].
#'
#' A dataset for which `measured` has no rows is not in the results. A warning
#' says how many there are.
#'
#' The file has a row per row that the analysis gave, with the master seed,
#' `setting` and `dataset` (what [rerun_datasets()] needs), the arguments and the labels.
#' Columns that hold tables themselves are only in `read_results()`.
#'
#' When a study is done, [simulation()] also saves what `summarise`
#' returns, as CSV files in `results/tables/<study>/`: `<name>.csv` for each
#' table of a list, or `table.csv` when it is one table. So `results/` is all
#' that someone else needs. Columns that hold lists stay out of the files, and
#' so does what is not a table, such as a plot. After a change in
#' `summarise`, call [simulation()] again: it makes the tables again and
#' runs nothing twice.
#'
#' `results/receipts/<study>.md` is the receipt of a study that is done. It has the
#' call to run it again with its seed, the R file, how many datasets ran and
#' failed, the core hours, and what was named in `ignore_changed_code`. The plan is
#' next to it, as `<study>.csv`. When functions came from your session, the
#' receipt says that it is not enough to run the study again.
#'
#' The receipt also says with which versions of R and the packages each setting
#' started: those that were loaded in your own R session, and those
#' that the study's functions use with `::`. A package that a function loads
#' itself, with `library()` inside it, is not there. To have it too, put
#' `library()` in your session, or at the top of the R file.
#'
#' @inheritParams rerun_datasets
#' @param drop_failed Leave out the datasets that failed, and the column
#'   `error`? One that failed with one method is left out for all.
#' @param ... What `summarise` takes besides the results.
#' @returns `read_results()`: a data frame. `save_results()`: the name of the
#'   file. `summarise_results()`: what `summarise` returns.
#' @family results
#' @export
#' @examples
#' old <- setwd(example_study())
#' simulation("plan/t_interval.csv", workers = 0)
#' head(read_results("t_interval"))
#' summarise_results("t_interval")
#' setwd(old)
read_results <- function(study, drop_failed = FALSE) {
  results <- results_so_far(open_study(project_find(study, parent.frame())))
  if (drop_failed) without_failed(results) else results
}

#' @rdname read_results
#' @export
save_results <- function(study) {
  opened <- open_study(project_find(study, parent.frame()))
  write_results(opened, results_so_far(opened))
}

#' @rdname read_results
#' @export
summarise_results <- function(study, ...) {
  opened <- open_study(project_find(study, parent.frame()))
  make_tables(opened, results_so_far(opened), ...)
}
