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

## The columns on how much to run stay out of it: they say nothing about a result
#' @rdname read_results
#' @export
save_results <- function(study) {
  opened <- open_study(plan_file_of(study))
  results <- results_of(opened)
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

#' @rdname read_results
#' @export
summarise_plan <- function(study, ...) {
  opened <- open_study(plan_file_of(study))
  if (!is.function(opened$functions$summarise_study)) {
    stop("The study ", opened$name, " has no function summarise_study(results)", call. = FALSE)
  }
  results <- results_of(opened)
  # a seed, for a study that draws random numbers here (a bootstrap)
  withr::with_seed(
    seeds_of(opened$seed, opened$name, "summarise_study", 0),
    opened$functions$summarise_study(results, ...)
  )
}
