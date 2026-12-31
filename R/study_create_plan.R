#' A plan: what runs, and until when
#'
#' `create_plan()` puts the design of a study and all its settings in one table,
#' with a row per task. `write_plan()` saves it as a CSV file. A study
#' without a `design` uses the CSV file with its own name.
#'
#' With the plan in a file of its own, a new target does not touch the study's
#' functions, and the CSV shows every row that runs, also in Git. The study has
#' only functions, and a run needs only its name:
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
#' @section The columns of the settings:
#' What you leave out gets no column.
#'
#' * `target`, `first_datasets`, `datasets_needed` and `batch`: numbers.
#' * `smoke`: the batches that a smoke test runs of that row. `2 1` is a batch of
#'   two datasets and one of one; an empty cell is a row that is not tried. You
#'   can change it by hand, also per row.
#' * `smoke_methods`: the methods it tries, with a `;` in between. The same in
#'   every row.
#' * `drop_failed`: `TRUE` or `FALSE`, the same in every row.
#'
#' @param design What you vary, from [create_design()] or any data frame. Its
#'   columns cannot have the name of a setting; see below.
#' @param target,first_datasets,batch The numbers of the stopping rule, as in
#'   [simulation()]: one for all rows, or one per row.
#' @param datasets_needed A fixed number of datasets, instead of `target` and
#'   `first_datasets`.
#' @param smoke,drop_failed As in [simulation()].
#' @returns `create_plan()`: a data frame, the design with a column for each
#'   setting. Put plans together with [rbind()], such as for rows with other
#'   targets. `write_plan()`: the name of the file, invisibly.
#' @family running
#' @export
#' @examples
#' plan <- create_plan(
#'   create_design(shape = c("normal", "skewed"), n = c(10, 50)),
#'   target = 0.015,
#'   first_datasets = 100,
#'   batch = 50,
#'   smoke = list(rows = list(n = 10))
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
  datasets_needed = NULL,
  smoke = list(),
  drop_failed = FALSE
) {
  check_columns(design, "design")
  taken <- intersect(names(design), c(plan_numbers, plan_settings))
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
  check_smoke(smoke, design, methods = NULL)
  check_drop_failed(drop_failed)
  plan <- plain_design(design)
  for (name in names(numbers)) {
    plan[[name]] <- rep_len(numbers[[name]], nrow(design))
  }
  plain_design(add_settings(plan, smoke, drop_failed))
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
  # with the same checks
  do.call(create_plan, parts)
  write_whole(file, function(partial) {
    write_plan_file(plan, partial)
    check_same_when_read(plan, read_plan(partial))
  })
  invisible(file)
}
