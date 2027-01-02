## =====================================================================
##  What the analysis gets: create_analysis(), its columns in a plan, and what
##  is passed in the end. Nothing is passed because its name is the same
## =====================================================================

#' Give the analysis values
#'
#' `analyse = fit` is enough when `fit()` needs only the data. Use
#' `create_analysis()` when it needs more: an argument of the `generate` function,
#' such as the true value to compare an estimate with, or a value of its own.
#'
#' The analysis gets only what you write here, also when it has `...`. An
#' argument with the same name in both functions can mean something else in each,
#' such as `alpha` for an intercept and for a significance level. So that is an
#' error, until you say what the analysis gets.
#'
#' It always gets `data`, and `method` when there are methods. It gets `dataset`,
#' the number of the dataset, if it has an argument with that name.
#'
#' The results have no column for a value of the analysis itself. The plan shows
#' it: see [create_plan()]. Another value later counts as changed code, so the
#' run stops. To compare several values on the same data, such as `alpha = 0.05`
#' and `alpha = 0.1`, make them methods: see [create_method()].
#'
#' @param .fn The function that analyses one dataset, or its name as text, for a
#'   plan in a file that does not have the function.
#' @param ... Arguments of `.fn`, each with one value, such as `draws = 1000`.
#'   For the default of `.fn`, leave it out.
#' @param .from_generate Which arguments of the `generate` function it gets too,
#'   with the value of each setting: `"n"` for an argument with the same name,
#'   and `c(truth = "beta")` to pass `beta` as the argument `truth`. What a
#'   setting does not give is not passed.
#' @returns What `analyse` in [simulation()] and [create_plan()] needs, or
#'   `.analyse` in [create_task()].
#' @family running
#' @export
#' @examples
#' sample_of <- function(n, mean) rnorm(n, mean)
#' interval <- function(data, truth, level = 0.95) {
#'   limits <- t.test(data, conf.level = level)$conf.int
#'   covered <- limits[1] <= truth && truth <= limits[2]
#'   list(measured = data.frame(covered))
#' }
#'
#' create_plan(
#'   generate = sample_of,
#'   tasks = create_task(n = c(10, 50), mean = c(0, 1)),
#'   analyse = create_analysis(
#'     interval,
#'     .from_generate = c(truth = "mean"),
#'     level = 0.9
#'   ),
#'   precision_measure = measure_mcse(0.01)
#' )
create_analysis <- function(.fn, ..., .from_generate = NULL) {
  values <- list(...)
  task_check_names(values, "create_analysis")
  check_plain_columns(values)
  check_one_each(values)
  from <- check_from_generate(.from_generate)
  check_assigned_once(c(names(values), names(from)))
  is_text <- is.character(.fn) && length(.fn) == 1
  made <- if (is.function(.fn)) {
    # without a name, simulation() gives it one
    list(name = name_in_code(substitute(.fn)), fn = .fn)
  } else if (is_text) {
    task_function(.fn, NULL, ".fn")
  } else {
    cli::cli_abort("{.arg .fn} must be a function, or its name as text.")
  }
  if (!is.null(made$fn)) {
    given <- c(names(values), names(from))
    analysis_check_arguments(made$name %||% "analyse", made$fn, given)
    check_not_shortened(made$fn, given, "The analysis")
  }
  structure(
    c(made, list(values = values, from_generate = from)),
    class = "simulation_analysis"
  )
}

#' @export
print.simulation_analysis <- function(x, ...) {
  values <- paste0(
    names(x$values),
    " = ",
    vapply(x$values, as.character, ""),
    recycle0 = TRUE
  )
  text <- c(
    paste0("An analysis: ", x$name %||% "a function", "()"),
    if (length(x$from_generate) > 0) {
      paste("  from generate:", from_as_text(x$from_generate))
    },
    if (length(values) > 0) paste("  its own:", toString(values))
  )
  cat(text, sep = "\n")
  invisible(x)
}

## One value for each, and no empty one: in a plan that is a value not given
check_one_each <- function(values) {
  many <- names(values)[lengths(values) != 1]
  if (length(many) > 0) {
    cli::cli_abort(
      c(
        "{.arg {many[1]}} must have one value.",
        i = "Several analyses of the same data are methods: see {.fn create_method}."
      ),
      call = called_function()
    )
  }
  empty <- names(values)[vapply(values, is.na, NA)]
  if (length(empty) > 0) {
    cli::cli_abort(
      "{.arg {empty[1]}} is NA. For the default of the function, leave it out.",
      call = called_function()
    )
  }
}

## c(truth = "beta"), also for one without a name: c(n = "n")
check_from_generate <- function(from) {
  if (is.null(from)) {
    return(NULL)
  }
  plain <- function(x) all(nzchar(x) & !grepl("[,=]", x) & x == trimws(x))
  if (!is.character(from) || anyNA(from) || !plain(from)) {
    cli::cli_abort(
      "{.arg .from_generate} must be names of arguments of the {.arg generate} function, such as {.code c(truth = \"beta\")}.",
      call = called_function()
    )
  }
  to <- names(from) %||% rep("", length(from))
  to[to == ""] <- from[to == ""]
  stats::setNames(as.character(from), to)
}

check_assigned_once <- function(names) {
  twice <- names[duplicated(names)]
  if (length(twice) > 0) {
    cli::cli_abort(
      "The analysis gets two values for {.arg {twice[1]}}.",
      call = called_function()
    )
  }
}

## Does the function have these arguments?
analysis_check_arguments <- function(name, fn, given) {
  own <- intersect(given, c("data", "dataset"))
  if (length(own) > 0) {
    cli::cli_abort(
      "SimScheduler gives {.arg {own[1]}} to the analysis itself.",
      call = called_function()
    )
  }
  takes <- names(formals(fn))
  extra <- if (!"..." %in% takes) setdiff(given, takes)
  if (length(extra) > 0) {
    cli::cli_abort(
      "{.fn {name}} has no argument {.arg {extra}}.",
      call = called_function()
    )
  }
}


## ---- In a plan --------------------------------------------------------------

## The argument `analyse`, always as list(name, fn, values, from_generate)
analysis_given <- function(given, code, argument) {
  if (is.null(given)) {
    return(NULL)
  }
  if (!inherits(given, "simulation_analysis")) {
    return(task_function(given, code, argument))
  }
  if (is.null(given$name)) {
    # for its message
    task_function(given$fn, NULL, argument)
  }
  given
}

## The plan with the columns of `analyses`, one per row, NULL for a row without.
## They come before the measure
analysis_columns <- function(plan, analyses) {
  if (all(lengths(analyses) == 0)) {
    return(plan)
  }
  columns <- list()
  for (i in which(lengths(analyses) > 0)) {
    cells <- analysis_cells(analyses[[i]])
    for (name in names(cells)) {
      column <- columns[[name]] %||% plan[[name]] %||% rep(NA, nrow(plan))
      if (!is.na(column[i])) {
        cli::cli_abort(
          "{.code {name}} is in the plan already, so {.arg analyse} cannot have it too.",
          call = called_function()
        )
      }
      plan_check_kind(list(column, cells[[name]]), name)
      column[i] <- cells[[name]]
      columns[[name]] <- column
    }
  }
  arguments <- setdiff(names(columns), c("analyse", "from_generate"))
  columns <- columns[intersect(
    c("analyse", arguments, "from_generate"),
    names(columns)
  )]
  there <- intersect(names(columns), names(plan))
  plan[there] <- columns[there]
  new <- columns[setdiff(names(columns), there)]
  before <- names(plan)[cumsum(names(plan) == "precision_measure") == 0]
  after <- setdiff(names(plan), before)
  as.data.frame(
    c(as.list(plan[before]), new, as.list(plan[after])),
    optional = TRUE
  )
}

## What one analysis puts in its row, by the names of the columns
analysis_cells <- function(one) {
  values <- list()
  if (length(one$values) > 0) {
    values <- as.list(plain_design(one$values))
    names(values) <- paste0("arg_", one$name, "_", names(values))
  }
  from <- if (length(one$from_generate) > 0) {
    list(from_generate = from_as_text(one$from_generate))
  }
  c(list(analyse = one$name), values, from)
}

## c(n = "n", truth = "beta") is "n, truth = beta"
from_as_text <- function(from) {
  same <- names(from) == from
  toString(ifelse(same, from, paste(names(from), "=", from)))
}

from_of_text <- function(text) {
  if (is.null(text) || is.na(text)) {
    return(NULL)
  }
  parts <- strsplit(paste0(text, " "), ",", fixed = TRUE)[[1]]
  sides <- lapply(strsplit(parts, "=", fixed = TRUE), trimws)
  right <- lengths(sides) %in%
    1:2 &
    vapply(sides, function(x) all(nzchar(x)), NA)
  if (!all(right)) {
    cli::cli_abort(
      "{.code from_generate} in the plan must be names of arguments, such as {.val n, truth = beta}.",
      call = called_function()
    )
  }
  from <- vapply(sides, function(x) x[length(x)], "")
  stats::setNames(from, vapply(sides, `[`, "", 1))
}

## Those columns as the engine has them: own_<analyse>_<name>, and
## `from_generate`. `analyse`: the name of the function in each row
analysis_of_plan <- function(plan, analyse, simulation) {
  columns <- list()
  for (column in plan_arguments(plan)) {
    belongs <- argument_of(column, simulation)
    if (belongs$role == "analyse") {
      check_only_here(
        plan[[column]],
        analyse == belongs$fn,
        column,
        "analyse"
      )
      columns[[sub("^arg_", "own_", column)]] <- plan[[column]]
    }
  }
  if (!is.null(plan$from_generate)) {
    columns$from_generate <- as.character(plan$from_generate)
  }
  columns
}


## ---- For one task -----------------------------------------------------------

## What `analyse` gets next to the data: list(runs = 5, truth = 0.3), from a row
## of the engine's plan. In one order, whatever the order in which it is written
analysis_assigned <- function(row) {
  long <- paste0("own_", row$analyse, "_")
  own <- row[names(row)[startsWith(names(row), long)]]
  names(own) <- substring(names(own), nchar(long) + 1)
  own <- without_na(own)
  from <- from_of_text(row$from_generate)
  check_assigned_once(c(names(own), names(from)))
  given <- arguments_of(row, 1)
  from <- from[from %in% names(given)]
  assigned <- c(own, stats::setNames(given[from], names(from)))
  assigned[sort(as.character(names(assigned)), method = "radix")]
}

## Is it said what the analysis gets, and does it get all it needs? `from`: its
## arguments that come from `generate`, by the name they have here. `given`: the
## arguments of the task that are for `generate`
analysis_check <- function(fns, from, given, task, names) {
  takes <- names(formals(fns$analyse))
  makes <- union(names(formals(fns$generate)), given)
  unknown <- if (!"..." %in% makes) setdiff(from, makes)
  if (length(unknown) > 0) {
    cli::cli_abort(
      "{.fn {names$generate}} has no argument {.arg {unknown[1]}}, which {.arg .from_generate} names.",
      call = called_function()
    )
  }
  said <- union(names(fns$assigned), names(from))
  analysis_check_arguments(names$analyse, fns$analyse, said)
  if (!is.null(fns$method) && "method" %in% said) {
    cli::cli_abort(
      "{task}: {.arg method} is what {.arg methods} gives to the analysis.",
      call = called_function()
    )
  }
  both <- setdiff(
    intersect(takes, makes),
    c(said, "data", "dataset", "method", "...")
  )
  if (length(both) > 0) {
    cli::cli_abort(
      c(
        "{.fn {names$generate}} and {.fn {names$analyse}} both have an argument {.arg {both[1]}}. Is it the same?",
        i = "If so: {.code create_analysis({names$analyse}, .from_generate = \"{both[1]}\")}.",
        i = "If not: give it a value, {.code create_analysis({names$analyse}, {both[1]} = ...)}, or another name."
      ),
      call = called_function()
    )
  }
  lacking <- lacking_values(fns$analyse, c("data", names(fns$assigned)))
  if (!is.null(fns$method)) {
    lacking <- setdiff(lacking, "method")
  }
  if (length(lacking) > 0) {
    cli::cli_abort(
      c(
        "{task}: there is no value for the argument {.arg {lacking[1]}} of {.fn {names$analyse}}.",
        i = "From {.fn {names$generate}}: {.code create_analysis({names$analyse}, .from_generate = c({lacking[1]} = \"...\"))}.",
        i = "A value of its own: {.code create_analysis({names$analyse}, {lacking[1]} = ...)}."
      ),
      call = called_function()
    )
  }
  check_not_shortened(fns$analyse, said, task)
}
