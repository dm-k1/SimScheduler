#' A small example study
#'
#' Copies a small study to a folder, to run, read and change: how often does the
#' 95% t interval of a mean contain the true mean, with normal and with skewed
#' data? Each task runs until the coverage is known to an MCSE of 0.015. It
#' takes about a second.
#'
#' @param folder Where to put it: a folder that does not exist yet.
#' @returns The plan file, for [run_plans()]. The study's functions are in
#'   `studies/t_interval.R` in the same folder.
#' @family running
#' @export
#' @examples
#' plan <- example_study()
#' read.csv(plan)
#' cat(readLines(file.path(dirname(dirname(plan)), "studies", "t_interval.R")),
#' sep = "\n")
example_study <- function(folder = tempfile("example-")) {
  if (file.exists(folder)) {
    cli::cli_abort("{.file {folder}} exists already.")
  }
  dir.create(folder, recursive = TRUE)
  parts <- list.files(
    system.file("example", package = "SimScheduler"),
    full.names = TRUE
  )
  file.copy(parts, folder, recursive = TRUE)
  file.path(folder, "plan", "t_interval.csv")
}
