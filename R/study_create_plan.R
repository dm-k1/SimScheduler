#' A plan: what runs, and until when
#'
#' `create_plan()` puts the design of a study and its numbers in one table, with
#' a row per task. `write_plan()` saves it as a CSV file. A study
#' without a `design` uses the CSV file with its own name.
#'
#' With the plan in a file of its own, a new target does not touch the study's
#' functions, and the CSV shows every row that runs, also in Git:
#'
#' ```
#' plan/<study>.R      makes the plan, and ends with write_plan()
#' plan/<study>.csv    what runs
#' studies/<study>.R   the functions, and simulation() without a design
#' ```
#'
#' Only the CSV counts, so run the R file again after a change in it. For a small
#' study, `design`, `target` and the others can be given to [simulation()]
#' itself, without a plan.
#'
#' @param design What you vary, from [create_design()] or any data frame. Its
#'   columns cannot have the name of one of the numbers below.
#' @param target,first_datasets,batch The numbers of the stopping rule, as in
#'   [simulation()]: one for all rows, or one per row.
#' @param datasets_needed A fixed number of datasets, instead of `target` and
#'   `first_datasets`.
#' @returns `create_plan()`: a data frame, the design with a column for each
#'   number. Put plans together with [rbind()], such as for rows with other
#'   targets. `write_plan()`: the name of the file, invisibly.
#' @family running
#' @export
#' @examples
#' plan <- create_plan(
#'   create_design(shape = c("normal", "skewed"), n = c(10, 50)),
#'   target = 0.015,
#'   first_datasets = 100,
#'   batch = 50
#' )
#' plan
#'
#' file <- write_plan(plan, file.path(tempdir(), "plan", "t_interval.csv"))
#' cat(readLines(file), sep = "\n")
create_plan <- function(
  design,
  target = NULL,
  first_datasets = NULL,
  batch = if (is.null(datasets_needed)) first_datasets else 1,
  datasets_needed = NULL
) {
  check_columns(design, "design")
  taken <- intersect(names(design), plan_numbers)
  if (length(taken) > 0) {
    cli::cli_abort(
      "{.arg design}: a column cannot be called {.code {taken[1]}}, because a plan has a column with that name."
    )
  }
  check_numbers_given(
    c(target = !is.null(target), first_datasets = !is.null(first_datasets)),
    fixed = !is.null(datasets_needed)
  )
  numbers <- list(
    target = target,
    first_datasets = first_datasets,
    datasets_needed = datasets_needed,
    batch = batch
  )
  numbers <- Filter(Negate(is.null), numbers)
  for (name in names(numbers)) {
    check_numbers(numbers[[name]], name, whole = name != "target")
  }
  check_one_or_each(numbers, nrow(design))
  plan <- plain_design(design)
  for (name in names(numbers)) {
    plan[[name]] <- rep_len(numbers[[name]], nrow(design))
  }
  plain_design(plan)
}

#' @rdname create_plan
#' @param plan What `create_plan()` gives.
#' @param file The CSV file to write, such as `plan/<study>.csv` in the project
#'   folder. The folder is made when it is not there.
#' @export
write_plan <- function(plan, file) {
  check_columns(plan, "plan")
  plan <- plain_design(plan)
  parts <- plan_parts(plan)
  check_columns(parts$design, "plan")
  # with the same checks on the numbers
  do.call(create_plan, parts)
  write_whole(file, function(partial) {
    write_plan_file(plan, partial)
    check_same_when_read(plan, read_plan(partial))
  })
  invisible(file)
}
