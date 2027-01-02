#' A plan: what runs, and until when
#'
#' `create_plan()` makes a table with a row per setting: its arguments and all
#' options. [simulation()] runs it. `write_plan()` saves it as a CSV file, and
#' `simulation("plan/<study>.csv")` runs that.
#'
#' With the plan in a file of its own, a new target does not touch the functions,
#' and the CSV shows every row that runs, also in Git. Such a study has these
#' files:
#'
#' ```
#' plan/<study>.R      makes the plan, and ends with write_plan()
#' plan/<study>.csv    what runs
#' studies/<study>.R   the functions: the `rfile` of the plan
#' ```
#'
#' Only the CSV counts, so run the R file again after a change in it. For a small
#' study, give the same arguments to [simulation()] itself, without a plan.
#'
#' @section The columns:
#' You write `n = 50`, and the plan has the name in full. So an argument can have
#' any name, and a typing mistake is found.
#'
#' * `task`: a number. The rows of one [create_task()] have the same. It changes
#'   no data: it only says of which rows a smoke test tries the first.
#' * `study` and `rfile`: the name of the study, and the file with its functions.
#' * `generate`: the name of a function.
#' * `arg_make_data_n`: the argument `n` of the function `make_data()`. An empty
#'   cell is not passed. The results and the names of settings have just `n`.
#' * `label_kind`: only for the results tables, as `kind`.
#' * `analyse`: the name of the function that analyses, when it was given here.
#' * `arg_fit_draws`: a value that [create_analysis()] gives the function `fit()`.
#' * `from_generate`: what `fit()` gets from the arguments of `generate`, such as
#'   `n, truth = beta`.
#' * `precision_measure` and `target`: the name of the measure and its number.
#' * `first_datasets` and `batch`: numbers.
#' * `max_failed_datasets`: a number. Without the column, or in an empty cell, it is
#'   5.
#' * `methods` and `summarise`: their names.
#' * `drop_failed`: `TRUE` or `FALSE`.
#'
#' `study`, `rfile`, `methods`, `summarise` and `drop_failed` are about the whole
#' study: they are the same in every row, and there is no column for what you leave
#' out. The master seed is not in a plan: it is the `seed` of [simulation()].
#'
#' You can change the CSV by hand, also per row.
#'
#' Each plan counts its tasks from 1. When you put two together with [rbind()],
#' rows with the same number become one task, so give the second other numbers
#' first. A list of tasks in one `create_plan()` needs nothing.
#'
#' @inheritParams simulation
#' @param generate The function that makes one dataset, or its name as text, for
#'   a plan in a file that does not have the function. With a name, a wrong
#'   argument is only found when the study runs.
#' @param analyse The function that analyses it, its name, or what
#'   [create_analysis()] gives. Leave it out to give it to [simulation()].
#' @param methods,summarise As in [simulation()], or the name as text. A plan has
#'   only the name, so a list of methods must have one, as in `methods = compared`.
#' @param study The name of the study. `NULL`: that of the CSV file, or what
#'   [simulation()] says.
#' @param rfile The R file that has the functions. `NULL`: they come from the
#'   session, or [simulation()] says it. See [studies].
#' @returns `create_plan()`: a data frame. `write_plan()`: the name of the file,
#'   invisibly.
#' @family running
#' @export
#' @examples
#' plan <- create_plan(
#'   generate = "sample_of",
#'   analyse = create_analysis("t_interval", .from_generate = c(truth = "mean")),
#'   tasks = create_task(shape = c("normal", "skewed"), n = c(10, 50), mean = 1),
#'   precision_measure = measure_mcse(0.015),
#'   summarise = "coverage_table",
#'   rfile = "studies/t_interval.R"
#' )
#' plan
#'
#' file <- write_plan(plan, file.path(tempdir(), "plan", "t_interval.csv"))
#' cat(readLines(file), sep = "\n")
create_plan <- function(
  generate,
  analyse = NULL,
  tasks = NULL,
  precision_measure = NULL,
  methods = NULL,
  summarise = NULL,
  first_datasets = NULL,
  batch = 50,
  max_failed_datasets = 5,
  drop_failed = FALSE,
  study = NULL,
  rfile = NULL
) {
  once <- list(
    study = study,
    rfile = rfile,
    methods = given_methods(methods, name_in_code(substitute(methods))),
    summarise = given_function(
      summarise,
      name_in_code(substitute(summarise)),
      "summarise"
    )
  )
  for (name in c("methods", "summarise")) {
    if (isTRUE(once[[name]]$nameless)) {
      cli::cli_abort(c(
        "{.arg {name}} must have a name, because a plan has only the name.",
        i = "Such as {.code my_{name} <- ...}, and then {.code {name} = my_{name}}."
      ))
    }
    once[[name]] <- once[[name]]$name
  }
  plan <- plan_build(
    tasks,
    if (!missing(generate)) {
      task_function(generate, name_in_code(substitute(generate)), "generate")
    },
    analysis_given(analyse, name_in_code(substitute(analyse)), "analyse"),
    precision_measure,
    first_datasets,
    batch,
    max_failed_datasets,
    drop_failed,
    once
  )
  if (measure_unnamed %in% plan$precision_measure) {
    cli::cli_abort(c(
      "{.arg precision_measure} must be a measure with a name, because a plan has only the name.",
      i = "{.code measure_own <- create_measure(...)}, and then {.code precision_measure = measure_own(0.1)}."
    ))
  }
  plan
}

#' @rdname create_plan
#' @param plan What `create_plan()` gives.
#' @param file The CSV file to write, such as `plan/<study>.csv` in the project
#'   folder. The folder is made when it is not there.
#' @export
write_plan <- function(plan, file) {
  # in the file of a study that is being read: a run does not change its plan
  if (being_read$now) {
    return(invisible(file))
  }
  plan <- plan_check(plan)
  write_whole(file, function(partial) {
    write_plan_file(plan, partial)
    check_same_when_read(plan, read_plan(partial))
  })
  invisible(file)
}
