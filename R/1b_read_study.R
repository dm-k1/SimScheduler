#' Read a plan and its study
#'
#' Checks the two files as [run_plans()] does, and gives what is in them. Useful
#' to try or test a study's functions on their own.
#'
#' @inheritParams run_one
#' @param seed The master seed the functions make their own seeds from.
#' @returns A list with `plan`, a data frame with the name of each `task`;
#'   `arguments`, per task what its function gets (with `methods`: per method, as
#'   `<task>/<method>`); and `functions`, an
#'   environment with the study's functions.
#' @family running
#' @export
#' @examples
#' study <- read_study(example_study())
#' names(study$arguments)
#' study$functions$t_interval(shape = "normal", n = 10)
read_study <- function(study, seed = 0) {
  file <- plan_file_of(study)
  plan <- read_plan(file)
  functions <- load_study(file, seed)
  each <- with_methods(plan, functions)
  arguments <- lapply(seq_len(nrow(each)), function(i) arguments_of(each, i))
  names(arguments) <- each$id
  list(plan = plan, arguments = arguments, functions = functions)
}
