#' Read a plan and its study
#'
#' Checks the two files as [run_plans()] does, and gives what is in them. Useful
#' to try or test a study's functions on their own.
#'
#' @inheritParams run_one
#' @param seed The master seed the functions make their own seeds from.
#' @returns A list with `plan`, a data frame with the name of each `task`;
#'   `conditions`, per task what its functions get as `condition`; and `functions`, an
#'   environment with the study's functions.
#' @family running
#' @export
#' @examples
#' study <- read_study(example_study())
#' names(study$conditions)
#' study$functions$sample_of(study$conditions$sample_of_normal_n10, 1)
read_study <- function(study, seed = 0) {
  file <- plan_file_of(study)
  plan <- read_plan(file)
  conditions <- lapply(seq_len(nrow(plan)), function(i) condition_of(plan, i))
  names(conditions) <- plan$task
  list(plan = plan, conditions = conditions, functions = load_study(file, seed))
}
