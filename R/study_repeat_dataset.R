#' Run one dataset again
#'
#' Makes one dataset and analyses it, with the seed it has in a run and the
#' present code. Works for any dataset, also one that never ran. Saves nothing.
#'
#' @param study The study's name, when the working folder is its project or the
#'   folder around it, or else its file.
#' @param task,dataset Which one: one task and one number, as in the columns of
#'   the results.
#' @param method For a study with `methods`: one of them. `NULL`: all.
#' @returns A list with `data`, what `generate` made, and
#'   `results`, its `measured` and `other` in one table.
#' @family results
#' @export
#' @examples
#' study <- example_study()
#' one <- run_one(study, "sample_of_skewed_n10", 7)
#' one$data
#' one$results
run_one <- function(study, task, dataset, method = NULL) {
  opened <- open_study(study_file_of(study))
  check_seeds_made_with(opened)
  check_dataset(dataset)
  seed <- dataset_seeds(opened$seed, opened$name, task, dataset)
  each <- lapply(find_tasks(opened, task, method), function(task) {
    for_analysis <- analysis_seeds(seed, task$arguments[["method"]], dataset)
    one <- run_without_globals(
      task$fns,
      run_dataset(task$fns, task$arguments, dataset, seed, for_analysis)
    )
    results <- results_in(one$returned, task$taken)
    if (!is.na(task$row$methods)) {
      results <- cbind(
        method = rep(task$arguments$method, nrow(results)),
        results
      )
    }
    list(data = one$data, results = results)
  })
  results <- dplyr::bind_rows(lapply(each, `[[`, "results"))
  list(data = each[[1]]$data, results = results)
}

#' Read a saved batch, or run it again
#'
#' `read_batch()` gives a batch as it was saved. `rerun_batch()` runs the same
#' datasets again with the present code, to compare. It saves nothing.
#'
#' @inheritParams run_one
#' @param task The task, as in the column `task` of the results.
#' @param number The number of the batch.
#' @param method For a study with `methods`: which of them.
#' @returns A list with `results`, `measured` (which of its columns were in
#'   `measured`), and `datasets`: per dataset its
#'   seed, seconds, error (`NA`: it succeeded) and warnings (`NA`: none).
#'   `read_batch()` also gives the `master_seed` and `seeds_made_with`, how
#'   seeds were made from it.
#' @family results
#' @export
#' @examples
#' study <- example_study()
#' run_simulations(study, workers = 0, budget = 1)
#' batch <- read_batch(study, "sample_of_skewed_n10", 1)
#' identical(batch$results, rerun_batch(study, "sample_of_skewed_n10",
#' 1)$results)
read_batch <- function(study, task, number, method = NULL) {
  opened <- open_study(study_file_of(study))
  batches <- read_batches(find_one_task(opened, task, method)$folder)
  batches[[as.character(number)]] %||%
    cli::cli_abort(
      "There is no batch {number}. There are: {names(batches)}.",
      call = called_function()
    )
}

#' @rdname read_batch
#' @export
rerun_batch <- function(study, task, number, method = NULL) {
  opened <- open_study(study_file_of(study))
  check_seeds_made_with(opened)
  datasets <- read_batch(study, task, number, method)$datasets
  task <- find_one_task(opened, task, method)
  for_analysis <- analysis_seeds(
    datasets$seed,
    task$arguments[["method"]],
    datasets$dataset
  )
  run_without_globals(
    task$fns,
    run_batch(
      task$fns,
      task$arguments,
      datasets$dataset,
      datasets$seed,
      for_analysis,
      task$taken
    )
  )
}


## Another number, such as 7.5, would silently give a dataset with the wrong
## number
check_dataset <- function(dataset) {
  if (!rlang::is_integerish(dataset, n = 1, finite = TRUE) || dataset < 1) {
    cli::cli_abort(
      "{.arg dataset} must be one whole number, 1 or more.",
      call = called_function()
    )
  }
}


## ---- Finding a task ---------------------------------------------------------

## The tasks of a row of the design: one, or one per method. `method`: only that
## one
find_tasks <- function(opened, task, method = NULL) {
  if (length(task) != 1) {
    cli::cli_abort(
      "{.arg task} must be the name of one task.",
      call = called_function()
    )
  }
  tasks <- Filter(function(one) one$name == task, opened$tasks)
  if (length(tasks) == 0) {
    cli::cli_abort(
      "{opened$name} has no task {.val {task}}.",
      call = called_function()
    )
  }
  if (is.null(method)) {
    return(tasks)
  }
  found <- Filter(
    function(one) identical(one$arguments[["method"]], method),
    tasks
  )
  if (length(found) == 0) {
    cli::cli_abort(
      "{task} has no method {.val {method}}.",
      call = called_function()
    )
  }
  found
}

## The same, but one task: an error when the row has several and `method` does
## not say which
find_one_task <- function(opened, task, method) {
  tasks <- find_tasks(opened, task, method)
  if (length(tasks) > 1) {
    # nolint next: object_usage_linter. In the message.
    methods <- vapply(tasks, function(one) one$arguments$method, "")
    cli::cli_abort(
      "Give the {.arg method}: {.or {.val {methods}}}.",
      call = called_function()
    )
  }
  tasks[[1]]
}
