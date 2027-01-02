#' Read a study without running it
#'
#' Checks the file as [run_simulations()] does, and gives what is in it. Useful
#' to try or test a study's functions on their own.
#'
#' @inheritParams rerun_datasets
#' @param seed The master seed the functions make their own seeds from.
#' @returns A list with `tasks`, a data frame with the name of each setting, its
#'   arguments and labels, and how much runs; `arguments`, per setting what
#'   `generate` and the method get (with `methods`: as `<setting>/<method>`); and
#'   `functions`, an environment with all that the file makes.
#' @family running
#' @export
#' @examples
#' study <- read_study(example_study())
#' study$tasks
#' study$functions$sample_of(shape = "normal", n = 10, mean = 1)
read_study <- function(study, seed = 0) {
  simulation <- load_study(study_file_of(study), seed)
  plan <- make_plan(simulation)
  each <- with_methods(plan, simulation)
  arguments <- lapply(seq_len(nrow(each)), function(i) arguments_of(each, i))
  names(arguments) <- each$id
  list(
    tasks = cbind(
      plan["setting"],
      for_results(plan),
      data.frame(
        target = plan$target,
        first_datasets = plan$first,
        batch = plan$batch
      )
    ),
    arguments = arguments,
    functions = simulation$functions
  )
}
