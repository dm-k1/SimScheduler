#' Run one dataset again
#'
#' Makes one dataset and analyses it, with the seed it has in a run and the
#' present code. Works for any dataset, also one that never ran. Saves nothing.
#'
#' @param study The study's name, when the working folder is its project or the
#'   folder around it, or else its plan file.
#' @param task,dataset Which one, as in the columns of the results.
#' @returns A list with `data`, what the study's function in `generate` made, and
#'   `results`, what `analyse()` gave.
#' @family results
#' @export
#' @examples
#' plan <- example_study()
#' one <- run_one(plan, "sample_of_skewed_n10", 7)
#' one$data
#' one$results
run_one <- function(study, task, dataset) {
  opened <- open_study(plan_file_of(study))
  task <- find_task(opened, task)
  seed <- seeds_of(opened$seed, opened$name, task$name, dataset)
  functions <- opened$functions
  run_dataset(
    functions[[task$condition$generate]],
    functions$analyse,
    task$condition,
    dataset,
    seed
  )
}

#' Read a saved batch, or run it again
#'
#' `read_batch()` gives a batch as it was saved. `rerun_batch()` runs the same
#' datasets again with the present code, to compare. It saves nothing.
#'
#' @inheritParams run_one
#' @param task The task, as in the column `task` of the results.
#' @param number The number of the batch.
#' @returns A list with `results`, and `datasets`: per dataset its
#'   seed, seconds and error (`NA`: it succeeded). `read_batch()` also gives the
#'   `master_seed`.
#' @family results
#' @export
#' @examples
#' plan <- example_study()
#' run_plans(plan, workers = 0, budget = 1)
#' batch <- read_batch(plan, "sample_of_skewed_n10", 1)
#' identical(batch$results, rerun_batch(plan, "sample_of_skewed_n10", 1)$results)
read_batch <- function(study, task, number) {
  opened <- open_study(plan_file_of(study))
  readRDS(batch_file(find_task(opened, task)$folder, number))
}

#' @rdname read_batch
#' @export
rerun_batch <- function(study, task, number) {
  opened <- open_study(plan_file_of(study))
  condition <- find_task(opened, task)$condition
  datasets <- read_batch(study, task, number)$datasets
  functions <- opened$functions
  run_batch(
    functions[[condition$generate]],
    functions$analyse,
    condition,
    datasets$dataset,
    datasets$seed
  )
}
