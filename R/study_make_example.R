#' A small example study
#'
#' Copies a small study to a folder, to run, read and change: how often does the
#' 95% t interval of a mean contain the true mean, with normal and with skewed
#' data? Each setting runs until the coverage is known to an MCSE of 0.015. It
#' takes about a second. What runs is in `plan/t_interval.csv`, made by the R file
#' next to it, and the functions are in `studies/t_interval.R`.
#'
#' @param folder Where to put it: a folder that does not exist yet.
#' @returns The folder. From there, `simulation("plan/t_interval.csv")` runs it.
#' @family running
#' @export
#' @examples
#' folder <- example_study()
#' list.files(folder, recursive = TRUE)
#' cat(readLines(file.path(folder, "studies/t_interval.R")), sep = "\n")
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
  folder
}
