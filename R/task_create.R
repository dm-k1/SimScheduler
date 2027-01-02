#' One task of a study
#'
#' `create_task()` says what varies, for `tasks` in [simulation()] and
#' [create_plan()]. Give an argument several values, such as `n = c(10, 50)`, for
#' all combinations. Each combination is a setting: a row of the plan, with data
#' of its own, that stops by itself.
#'
#' Use several tasks for combinations that do not belong together, such as `n =
#' 50` with `k = 3` and `n = 200` with `k = 8`, or for other options.
#'
#' Without a dot it is an argument of the `generate` function. With a dot it is an
#' option or a label, for the whole task. What you leave out is as in
#' [create_plan()].
#'
#' A data frame for `tasks` is the same, with a row per task: `.target` is a
#' column there, and `.generate` and `.analyse` are names as text. It cannot have
#' `.precision_measure`, because a measure does not fit in a cell.
#'
#' The modes `"smoke"` and `"dry"` of [simulation()] try the first setting of
#' each task, so put a quick value first.
#'
#' @param ... The arguments of the `generate` function, each with one or more
#'   values, and `.label_...` for the results tables: `.label_kind = "small"` is
#'   the column `kind` there. See [studies].
#' @param .generate,.analyse Another function for this task, or for `.analyse`
#'   what [create_analysis()] gives.
#' @param .precision_measure Another measure, such as `measure_mcse(0.01)`.
#' @param .target Only another number for the measure of the whole plan.
#' @param .first_datasets,.batch,.max_failed_datasets Other numbers.
#' @returns A list that describes the task.
#' @family running
#' @export
#' @examples
#' sample_of <- function(shape, n) NULL
#' create_plan(
#'   generate = sample_of,
#'   tasks = list(
#'     create_task(shape = c("normal", "skewed"), n = c(10, 50)),
#'     create_task(shape = "skewed", n = 200, .target = 0.01, .batch = 10)
#'   ),
#'   precision_measure = measure_mcse(0.03)
#' )
create_task <- function(
  ...,
  .generate = NULL,
  .analyse = NULL,
  .precision_measure = NULL,
  .target = NULL,
  .first_datasets = NULL,
  .batch = NULL,
  .max_failed_datasets = NULL
) {
  values <- without_dot_labels(list(...))
  check_plain_columns(values)
  labels <- grep("^label_", names(values), value = TRUE)
  many <- labels[lengths(values[labels]) != 1]
  if (length(many) > 0) {
    cli::cli_abort(
      "{.arg .{many[1]}} must have one value: it is for the whole task."
    )
  }
  if (!is.null(.precision_measure)) {
    measure_check(.precision_measure, ".precision_measure")
  }
  task_new(
    values,
    list(
      generate = task_function(
        .generate,
        name_in_code(substitute(.generate)),
        ".generate"
      ),
      analyse = analysis_given(
        .analyse,
        name_in_code(substitute(.analyse)),
        ".analyse"
      ),
      precision_measure = .precision_measure,
      target = .target,
      first_datasets = .first_datasets,
      batch = .batch,
      max_failed_datasets = .max_failed_datasets
    )
  )
}

## The names of `...`: an argument without a dot, or a label with one. A label
## is called `label_kind` in the plan
without_dot_labels <- function(values) {
  task_check_names(values, "create_task")
  given <- as.character(names(values))
  label <- startsWith(given, ".label_")
  unknown <- given[startsWith(given, ".") & !label]
  if (length(unknown) > 0) {
    cli::cli_abort(
      c(
        "{.fn create_task} has no option {.arg {unknown[1]}}.",
        i = "The options are {.arg {task_options()}}, and {.arg .label_...}."
      ),
      call = called_function()
    )
  }
  no_dot <- given[startsWith(given, "label_")]
  if (length(no_dot) > 0) {
    cli::cli_abort(
      "A label begins with a dot: {.arg .{no_dot[1]}}.",
      call = called_function()
    )
  }
  names(values)[label] <- substring(given[label], 2)
  values
}

task_options <- function() setdiff(names(formals(create_task)), "...")

## `values`: each with one or more. `options`: what is only for this task
task_new <- function(values, options) {
  check_task_options(options)
  structure(
    list(
      settings = plan_combinations(values),
      options = Filter(Negate(is.null), options)
    ),
    class = "simulation_task"
  )
}

#' @export
print.simulation_task <- function(x, ...) {
  # nolint next: object_usage_linter. In the message.
  values <- vapply(x$settings, function(value) toString(unique(value)), "")
  cat(
    cli::format_message(c(
      "A task with {nrow(x$settings)} setting{?s}:",
      " " = "{paste0(names(values), ' = ', values, recycle0 = TRUE)}"
    )),
    sep = "\n"
  )
  invisible(x)
}

check_task_options <- function(options) {
  if (!is.null(options$precision_measure) && !is.null(options$target)) {
    cli::cli_abort(
      "Give {.arg .precision_measure} or {.arg .target}, and not both: each has the number.",
      call = called_function()
    )
  }
  for (name in c("target", "first_datasets", "batch", "max_failed_datasets")) {
    value <- options[[name]]
    if (is.null(value)) {
      next
    }
    if (length(value) != 1) {
      cli::cli_abort(
        "{.arg .{name}} must be one number.",
        call = called_function()
      )
    }
    if (name == "max_failed_datasets") {
      check_max_failed(value, ".max_failed_datasets")
      next
    }
    # measure_count() has no first datasets
    if (name != "first_datasets" || !identical(as.double(value), 0)) {
      check_numbers(value, paste0(".", name), whole = name != "target")
    }
  }
}

## The rows of the argument `tasks`: one task, a list of them, or a data frame.
## Each is list(task, values, options). `task`: its number. NULL: one setting
## without values
task_rows <- function(tasks) {
  if (is.null(tasks)) {
    tasks <- task_new(list(), list())
  }
  if (inherits(tasks, "simulation_task")) {
    tasks <- list(tasks)
  } else if (is.data.frame(tasks) && nrow(tasks) > 0) {
    tasks <- tasks_of_table(tasks)
  }
  are_tasks <- is.list(tasks) &&
    length(tasks) > 0 &&
    all(vapply(tasks, inherits, NA, "simulation_task"))
  if (!are_tasks) {
    cli::cli_abort(
      "{.arg tasks} must be a list with what {.fn create_task} gives, or a data frame with one or more rows.",
      call = called_function()
    )
  }
  rows <- lapply(seq_along(tasks), function(number) {
    settings <- tasks[[number]]$settings
    lapply(seq_len(nrow(settings)), function(i) {
      list(
        task = as.double(number),
        values = as.list(settings[i, , drop = FALSE]),
        options = tasks[[number]]$options
      )
    })
  })
  do.call(c, rows)
}

## Every row is a task of its own
tasks_of_table <- function(table) {
  table <- plain_design(table)
  check_plain_columns(table)
  option <- startsWith(names(table), ".") &
    !startsWith(names(table), ".label_")
  # a measure does not fit in a cell
  known <- setdiff(task_options(), ".precision_measure")
  unknown <- setdiff(names(table)[option], known)
  if (length(unknown) > 0) {
    cli::cli_abort(
      c(
        "{.arg tasks}: a column cannot be called {.code {unknown[1]}}.",
        i = "With a dot they are options: {.code {known}}, and {.code .label_...}."
      ),
      call = called_function()
    )
  }
  lapply(seq_len(nrow(table)), function(i) {
    options <- as.list(table[i, option, drop = FALSE])
    names(options) <- sub("^[.]", "", names(options))
    # an empty cell is an option that is not given
    options <- without_na(options)
    if (!is.null(options$generate)) {
      options$generate <- task_function(options$generate, NULL, "generate")
    }
    if (!is.null(options$analyse)) {
      options$analyse <- analysis_given(options$analyse, NULL, "analyse")
    }
    task_new(
      without_dot_labels(as.list(table[i, !option, drop = FALSE])),
      options
    )
  })
}

## A function for a plan, which has only its name: list(name, fn). `given`: the
## function, or its name as text, and then `fn` is NULL. `code`: its name in the
## call
task_function <- function(given, code, argument) {
  if (is.null(given)) {
    return(NULL)
  }
  if (is.character(given) && length(given) == 1 && given %in% c(NA, "")) {
    given <- NULL
  }
  if (is.character(given) && length(given) == 1) {
    return(list(name = given))
  }
  if (!is.function(given)) {
    cli::cli_abort(
      "{.arg {argument}} must be a function, or its name as text.",
      call = called_function()
    )
  }
  if (is.null(code)) {
    cli::cli_abort(
      c(
        "{.arg {argument}} must be a function with a name.",
        i = "A plan has only the name: {.code make_data <- function(...)}, and then {.code {argument} = make_data}."
      ),
      call = called_function()
    )
  }
  list(name = code, fn = given)
}

task_check_names <- function(values, fn) {
  given <- names(values) %||% rep("", length(values))
  if (!all(nzchar(given))) {
    cli::cli_abort(
      "Every value in {.fn {fn}} needs a name, such as {.code n = 50}.",
      call = called_function()
    )
  }
  if (anyDuplicated(given)) {
    cli::cli_abort(
      "{.arg {given[duplicated(given)][1]}} is given twice.",
      call = called_function()
    )
  }
}
