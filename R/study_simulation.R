#' How to write a study
#'
#' A study is an R file, `studies/<study>.R` in a project folder. It has the
#' functions of the study, and ends with [simulation()], which says what to run
#' and until when. That can be in the file itself, as here, or in a plan of its
#' own: see below. [example_study()] makes a small one to look at and change.
#'
#' ```
#' library(SimScheduler)
#'
#' sample_of <- function(n, mean) rnorm(n, mean)
#' t_interval <- function(data, truth) ...
#' coverage_table <- function(results) ...
#'
#' simulation(
#'   generate = sample_of,
#'   analyse = create_analysis(t_interval, .from_generate = c(truth = "mean")),
#'   tasks = create_task(n = c(10, 50), mean = 1),
#'   precision_measure = measure_mcse(0.015),
#'   summarise = coverage_table
#' )
#' ```
#'
#' The analysis needs the true mean to see if the interval contains it, so it gets
#' `mean` as `truth`. When it needs only the data, `analyse = t_interval` is
#' enough.
#'
#' [run_simulations()] runs it. The folders `batches/`, `progress/` and
#' `results/` come next to `studies/`.
#'
#' @section The plan:
#' What runs and until when can be apart from the functions, in a table with a
#' row per setting. It has the arguments, the options, and the names of the
#' functions. The functions themselves stay in the study,
#' because a table has no code. There are three ways to give it, and they give
#' the same results:
#'
#' * **Inside `simulation()`**, with `tasks` and `precision_measure`, for a
#'   small study in one file.
#' * **In a CSV file**, for a study that lasts. `plan/<study>.R` makes it with
#'   [create_plan()] and [write_plan()]. A study without `generate` and `tasks`
#'   uses that file; for another place, give its path: `simulation(plan =
#'   "...")`. Git then shows which rows changed, and a new target leaves the
#'   study's file as it was. Only the CSV counts, so run the R file again after a
#'   change in it.
#' * **As a table in R:** `simulation(plan = create_plan(...))`.
#'
#' A change from one to another keeps the saved batches. The plan that the
#' results were made with is saved next to them, in
#' `results/versions/<study>_plan.csv`.
#'
#' @section Tasks and settings:
#' A task is what you write: one [create_task()], with one or more values for each
#' argument of the `generate` function. Every combination of the values is a
#' setting. A setting is one kind of dataset: it has data of its own, and stops
#' by itself. Methods are compared within a setting: see below.
#'
#' The plan has a number for each task, and a row for each setting:
#'
#' | `task` | `generate` | `arg_sample_of_n` |
#' |---|---|---|
#' | 1 | `sample_of` | 10 |
#' | 1 | `sample_of` | 50 |
#'
#' The results and the progress table have the name of the setting:
#'
#' | `mean` | `dataset` | `n` | `setting` |
#' |---|---|---|---|
#' | 0.93 | 1 | 10 | `sample_of_n10` |
#' | 1.02 | 1 | 50 | `sample_of_n50` |
#'
#' Every argument must be one of the `generate` function. It gets `dataset` too,
#' the number of the dataset, if it has an argument with that name.
#'
#' * An `NA` is not passed, so the function's default counts.
#' * A name that begins with `.label_` is only for the results tables:
#'   `.label_criterion` is the column `criterion` there.
#' * What differs only in the analysis, such as the `alpha` of a test, is a method:
#'   see below. One value for all goes in [create_analysis()].
#' * An argument holds only text, numbers, `TRUE` and `FALSE`. A formula, a model
#'   or a function is an error: make it in the study's file, and give its name.
#'   So is a number that is almost whole, because a calculation such as `0.29 *
#'   100` gives 28.999999999999996, and [rnorm()] then makes 28 numbers: use
#'   `round(0.29 * 100)`.
#'
#' Only the functions and their arguments decide what a dataset is. The labels
#' and how many datasets run can change without making saved results invalid.
#'
#' @section The functions:
#' **`generate`** makes one dataset, in any form.
#'
#' **`analyse`** gets it as `data`. Everything else that it needs, such as the
#' true value, you say with [create_analysis()]: nothing is passed because the
#' names happen to be the same. It returns a list:
#'
#' * `measured`: a data frame with what must become precise enough. For
#'   [measure_mcse()] that is one column, with one number per dataset. A measure
#'   of your own can use more columns and rows.
#' * `other`: a data frame with as many rows, with what is only saved, such as
#'   diagnostics. May be left out. It is not used to decide when a setting stops.
#'
#' Their columns need other names than the arguments and labels, `method` and
#' the arguments of the methods (with `methods`), `setting`, `dataset`, `master_seed` and `error`: the results get
#' those from the plan and from SimScheduler. A name that is taken is an
#' error, unless it is of a column that is `NA` in that row.
#'
#' `generate`, `analyse` and the methods find only what is in the study's file
#' and in packages, not the global variables of the session that starts the run.
#' So put everything they use in the file. For a shared file that is
#' `source("shared.R", local = TRUE)`.
#'
#' **`summarise`** makes the results tables: a data frame, or a list of them
#' with names. [run_simulations()] saves them when the study is done, and
#' [summarise_results()] gives them. It gets the rows of all datasets, with
#' `measured`, `other`, `dataset`, `setting`, the arguments and the labels, and
#' also the datasets that failed: see below.
#'
#' @section Datasets that fail:
#' When `generate`, `analyse` or a method gives an error, that dataset failed.
#' Others take its place, so it never counts for the precision. It stays in
#' the results, so that you can see it: as one row without `measured` and
#' `other`, and with the error in the column `error`, which is empty for the
#' others.
#'
#' `summarise` gets these rows too, so a plain `mean()` gives `NA` and you
#' notice. Not everything does: `aggregate()` with a formula leaves out an `NA`
#' silently, and `nrow()` counts the row. A run says how many datasets failed.
#' With `drop_failed = TRUE` in the plan or [simulation()], `summarise` gets only the
#' datasets that count, without the column `error`.
#'
#' A model that ran but did not converge has not failed. Return that as a column
#' in `other`, and decide in `summarise` what to do with it.
#'
#' @section Several methods:
#' To compare methods fairly, everything must be the same except the method: the
#' same settings, the same data and as many datasets. That is why
#' methods have an argument of their own, and are not an argument of a task.
#'
#' `methods` in [simulation()] is a list with a function per method, and
#' `analyse` gets one of them as `method`:
#'
#' ```
#' compared <- list(mean = function(x) mean(x), median = function(x) median(x))
#' ```
#'
#' A batch is a few datasets for one method, and this is what a worker does with
#' it:
#'
#' ```
#' for each dataset:
#'   set the dataset's seed
#'   data   <- generate(n)
#'   result <- analyse(data, method)
#' ```
#'
#' * **The same data.** `generate` never sees the method, so every method gets
#'   the same data. They are made again for each, not sent around.
#' * **The same number of datasets** for every method: the one that needs most
#'   decides. When a method is back and not precise enough, more datasets start
#'   for all of them, without waiting for the others.
#' * **A dataset that fails with one method** does not count for the others
#'   either. They do run it, so the results show what they gave there.
#'   `drop_failed = TRUE` leaves it out for all of them.
#' * **A method that fails too often** sets the whole setting aside, with all its
#'   methods: see `max_failed_datasets` in [run_simulations()].
#' * **A method can be added or changed** later, and only that one has to run.
#'   Every setting is saved for each method apart, so a change in one method leaves
#'   the others as they are. When `generate` or `analyse` changes, everything has
#'   to run again.
#'
#' The results have a column `method`, with its name in the list.
#'
#' To compare several values of an argument of a method, make it with
#' [create_method()]. Every combination is then a method:
#'
#' ```
#' fit_bayes <- function(data, prior, scale) ...
#' fit_t <- function(data) ...
#'
#' methods = list(
#'   bayes = create_method(
#'     fit_bayes,
#'     prior = c("normal", "cauchy"),
#'     scale = c(0.5, 1)
#'   ),
#'   t_test = fit_t
#' )
#' ```
#'
#' * `analyse` still calls `method(data)`: the arguments are filled in. Only the
#'   method gets them, and not `generate` or `analyse`.
#' * The name has the arguments in it, such as `bayes_normal_scale0.5`. The
#'   results also have a column for each argument, `NA` for a method without it,
#'   so you can plot an estimate by any of them.
#' * New values can be added later, and only those run. A new argument changes the
#'   names, so that method runs again, except where the argument is `NA`.
#' * Use arguments for other values in the same code, and separate methods for
#'   other code, such as `fit_normal()` and `fit_cauchy()`. A change in a function
#'   is a change for all its arguments.
#' * The data are made again for every combination. When that is slow and the
#'   method is quick, let one method return a row for each value in `measured`,
#'   with a measure of your own.
#'
#' @section When a setting stops:
#' `precision_measure` says it: `measure_mcse(0.015)` until the Monte Carlo
#' standard error (MCSE) of the mean is at most 0.015, and `measure_count(500)`
#' for a fixed number of datasets. For several means, or anything else than a
#' mean, make a measure of your own with [create_measure()].
#'
#' The first `first_datasets` datasets run before anything is measured. Then it
#' is worked out how many a setting needs, and those run in batches.
#'
#' @section Seeds:
#' Every dataset has one seed, made from the master seed of [run_simulations()],
#' the name of the `generate` function, the arguments that it gets with their
#' values, and the dataset's number. R's generator starts there, so
#' everything random in the dataset follows from it, whatever the size of the
#' batches. So the same dataset always gives the same numbers, and can be made
#' again on its own with [rerun_datasets()].
#'
#' The order in which you write arguments, methods, tasks or rows does not
#' change the seeds, and neither does the name of the study. Nor do the values that
#' only the analysis gets. Renaming the
#' `generate` function or one of its arguments does: that gives other random
#' numbers.
#'
#' Two studies with the same `generate` function, arguments and master seed get
#' the same data, which is good to compare them, but they are not independent. For
#' independent data, give [run_simulations()] another `seed`. The methods of a
#' setting get the same data too.
#'
#' The analysis starts at a seed of its own, made from the dataset's seed and
#' number. It is the same for every method, so that only the method differs. Two
#' methods that do the same give the same answers; a method that draws more
#' random numbers than another gets out of step with it. A measure and
#' `summarise` that draw random numbers have a seed too, so they give the same answer every time. The
#' functions can also use `master_seed`.
#'
#' A program outside R, such as Stan, needs a seed of its own: draw it in the
#' function, as in `seed <- sample.int(1e9, 1)`. Random numbers drawn inside
#' [parallel::mclapply()] on several cores do not follow from the seed either.
#'
#' @references Morris, T. P., White, I. R., & Crowther, M. J. (2019). Using
#'   simulation studies to evaluate statistical methods. *Statistics in
#'   Medicine, 38*(11), 2074-2102. \doi{10.1002/sim.8086}
#' @name studies
#' @family running
NULL

#' Describe a simulation study
#'
#' The end of a study's file: what to run, with which functions, and until when.
#' It runs nothing: [run_simulations()] does. A mistake that can be seen without
#' running, such as an argument that no function has, is an error right away.
#' What the functions get and return is in [studies].
#'
#' @param generate The function that makes one dataset. It needs a name of its
#'   own, because the seeds are made from it.
#' @param analyse The function that analyses it. When it needs more than the data,
#'   such as the true value: what [create_analysis()] gives.
#' @param tasks What varies: a [create_task()], such as `create_task(n = c(10,
#'   50))`, a list of them, or a data frame with a row per task. Without it, one
#'   kind of dataset runs.
#' @param precision_measure When a setting has enough datasets:
#'   `measure_mcse(0.02)`, until the mean is that precise, `measure_count(500)`, a fixed number, or
#'   one of your own. See [measure_mcse()].
#' @param summarise A function of all results, that makes the results tables.
#' @param methods Methods to compare when all the rest must stay the same: a
#'   list of functions with names, or of what [create_method()] gives when a
#'   method has arguments to compare. Each gets the same datasets, on its own worker. See
#'   [studies].
#' @param first_datasets How many datasets run before the first measurement.
#'   `NULL`: 100, and none with `measure_count()`.
#' @param batch How many datasets one worker does at a time. When fewer are
#'   needed, the batch is smaller. Take fewer when one dataset takes long.
#' @param drop_failed Leave the datasets that failed out of what `summarise`
#'   gets? They are always in the saved results. See [studies].
#' @param plan All this in one table, except `analyse`, `summarise` and `methods`:
#'   what [create_plan()] gives, or the path of a CSV file, seen from the working
#'   folder. In the file of a study, leave out `plan` and the tasks for the CSV
#'   file `plan/<study>.csv` in the project folder.
#' @returns A list that describes the study.
#' @family running
#' @export
#' @examples
#' # how often does a 95% interval contain the true mean?
#' sample_of <- function(n, mean) rnorm(n, mean)
#' interval <- function(data, truth) {
#'   limits <- t.test(data)$conf.int
#'   covered <- limits[1] <= truth && truth <= limits[2]
#'   list(measured = data.frame(covered))
#' }
#'
#' simulation(
#'   generate = sample_of,
#'   analyse = create_analysis(interval, .from_generate = c(truth = "mean")),
#'   tasks = create_task(n = c(10, 50), mean = c(0, 1)),
#'   precision_measure = measure_mcse(0.01)
#' )
#'
#' # an analysis that needs only the data, and a fixed number of datasets
#' mean_of <- function(data) list(measured = data.frame(mean = mean(data)))
#' simulation(
#'   generate = sample_of,
#'   analyse = mean_of,
#'   tasks = create_task(n = 10, mean = 0),
#'   precision_measure = measure_count(500)
#' )
simulation <- function(
  generate,
  analyse = NULL,
  tasks = NULL,
  precision_measure = NULL,
  first_datasets = NULL,
  batch = 50,
  summarise = NULL,
  methods = NULL,
  drop_failed = FALSE,
  plan = NULL
) {
  env <- parent.frame()
  given <- c(
    generate = !missing(generate),
    tasks = !is.null(tasks),
    precision_measure = !is.null(precision_measure),
    first_datasets = !is.null(first_datasets),
    batch = !missing(batch),
    drop_failed = !missing(drop_failed)
  )
  if (!given[["generate"]] && !given[["tasks"]] && is.null(plan)) {
    plan <- plan_of_study()
    if (is.null(plan)) {
      cli::cli_abort(
        "Give {.arg generate} and {.arg tasks}, or a {.arg plan}. Only in the file of a study can they be left out: then it is {.file plan/<study>.csv}."
      )
    }
  }
  direct <- list(
    generate = if (given[["generate"]]) {
      function_given(generate, name_in_code(substitute(generate)), "generate")
    },
    analyse = analyse_given(analyse, name_in_code(substitute(analyse))),
    measure = precision_measure
  )
  if (is.null(plan)) {
    plan <- plan_build(
      tasks,
      direct$generate,
      NULL,
      precision_measure,
      first_datasets,
      batch,
      drop_failed
    )
  } else {
    check_only_in_plan(given)
    plan <- plan_given(plan)
  }
  expanded <- expand_methods(methods)
  analyses <- analyses_of(plan, direct$analyse, env)
  plan <- with_analysis(plan, direct$analyse)
  described <- structure(
    list(
      plan = plan,
      generate = plan_functions(
        plan$generate,
        direct$generate,
        env,
        "generate"
      ),
      analyse = analyses,
      measures = measures_of(plan, direct$measure, env),
      summarise = summarise,
      methods = expanded$methods,
      settings = expanded$settings,
      names = list(
        # for the tasks of which the plan does not say it
        analyse = direct$analyse$name,
        summarise = name_in_code(substitute(summarise)) %||% "summarise"
      )
    ),
    class = "simulation"
  )
  check_simulation(described)
  # for load_study(): to make it again with stand-ins
  attr(described, "again") <- list(call = sys.call(), env = env)
  if (!is.null(being_loaded$found)) {
    being_loaded$found <- c(being_loaded$found, list(described))
  }
  described
}

## A function that simulation() gets itself, with its name: list(name, fn)
function_given <- function(fn, name, argument) {
  if (!is.function(fn)) {
    cli::cli_abort(
      "{.arg {argument}} must be a function, and not its name as text.",
      call = called_function()
    )
  }
  task_function(fn, name, argument)
}

## The same for `analyse`, which create_analysis() can have made: list(name, fn,
## values, from_generate). One without a name is called `analyse`
analyse_given <- function(analyse, name) {
  if (is.null(analyse)) {
    return(NULL)
  }
  if (!inherits(analyse, "simulation_analysis")) {
    return(function_given(analyse, name %||% "analyse", "analyse"))
  }
  # a name as text is for a plan
  function_given(analyse$fn, analyse$name %||% "analyse", "analyse")
  analyse$name <- analyse$name %||% "analyse"
  analyse
}

## What `analyse` in simulation() gives the function goes in the plan, for the
## tasks of which the plan does not name one
with_analysis <- function(plan, direct) {
  if (length(direct$values) + length(direct$from_generate) == 0) {
    return(plan)
  }
  not_named <- is.na(plan$analyse %||% rep(NA, nrow(plan)))
  analyses <- lapply(not_named, function(here) if (here) direct)
  analysis_columns(plan, analyses)
}

## The functions that analyse, by name. `direct`: for the tasks of which the plan
## does not name one
analyses_of <- function(plan, direct, env) {
  named <- plan$analyse[!is.na(plan$analyse)]
  if (length(named) == nrow(plan) && !is.null(direct)) {
    cli::cli_abort(
      "{.arg analyse} is in the plan for every task, so {.fn simulation} cannot have it too.",
      call = called_function()
    )
  }
  if (length(named) < nrow(plan) && is.null(direct)) {
    cli::cli_abort(
      "{.arg analyse} is missing: the function that analyses one dataset.",
      call = called_function()
    )
  }
  found <- plan_functions(named, NULL, env, "analyse")
  # one without a name is called `analyse` too
  same <- found[[direct$name %||% ""]]
  if (!is.null(same) && !identical(same, direct$fn)) {
    cli::cli_abort(
      "Two functions for {.arg analyse} are called {.fn {direct$name}}. Give one of them another name.",
      call = called_function()
    )
  }
  if (!is.null(direct)) {
    found[[direct$name]] <- direct$fn
  }
  found
}

## The measures, by name. `direct`: the one that simulation() gets itself
measures_of <- function(plan, direct, env) {
  names <- unique(plan$precision_measure)
  measures <- lapply(names, function(name) {
    if (!is.null(direct) && name == direct$name %||% measure_unnamed) {
      return(direct)
    }
    measure_by_name(name, env)
  })
  stats::setNames(measures, names)
}

## With a plan, its settings are only there. `inside`: which are given to
## simulation() itself, by name
check_only_in_plan <- function(inside) {
  if (any(inside)) {
    cli::cli_abort(
      c(
        "With {.arg plan}, {.fn simulation} cannot have {.arg {names(inside)[inside]}} too.",
        i = "The plan says what runs, and until when."
      ),
      call = called_function()
    )
  }
}

## Can `fn` be called with this many values, and with the arguments `also` by
## name?
takes_arguments <- function(fn, how_many, also = NULL) {
  if (!is.function(fn)) {
    return(FALSE)
  }
  takes <- formals(args(fn))
  has_default <- !vapply(takes, identical, NA, quote(expr = ))
  rest <- setdiff(names(takes)[-seq_len(how_many)], c(also, "..."))
  (length(takes) >= how_many || "..." %in% names(takes)) &&
    all(has_default[rest])
}

check_numbers <- function(x, name, whole = FALSE, least = 1) {
  ok <- is.numeric(x) && length(x) > 0 && all(is.finite(x)) && all(x > 0)
  if (ok && whole) {
    ok <- all(x %% 1 == 0) && all(x >= least)
  }
  if (!ok) {
    # nolint next: object_usage_linter. In the message.
    what <- if (whole) paste("whole numbers,", least, "or more") else "above 0"
    cli::cli_abort("{.arg {name}} must be {what}.", call = called_function())
  }
}

## `found`: what the simulation() calls gave since load_study() began to read a
## file. NULL: it reads none now
being_loaded <- new.env(parent = emptyenv())

## `sample_of` for sample_of and package::sample_of, NULL for code without a
## name
name_in_code <- function(code) {
  if (is.call(code) && as.character(code[[1]])[1] %in% c("::", ":::")) {
    code <- code[[3]]
  }
  if (is.name(code)) as.character(code)
}

#' @export
print.simulation <- function(x, ...) {
  # nolint next: object_usage_linter. In the message.
  plan <- make_plan(x)
  # nolint next: object_usage_linter. In the message.
  each <- if (!is.null(x$methods)) {
    paste(" with", length(x$methods), "methods each")
  }
  # nolint next: object_usage_linter. In the message.
  until <- paste(
    Map(
      measure_in_words,
      names(x$measures),
      split(plan$target, factor(plan$precision_measure, names(x$measures)))
    ),
    collapse = ", or "
  )
  # nolint next: object_usage_linter. In the message.
  functions <- unique(paste0(plan$generate, "() and then ", plan$analyse, "()"))
  cat(
    cli::format_message(c(
      "A simulation with {nrow(plan)} setting{?s}{each}, until {until}:",
      " " = "{functions}",
      i = "To run it, save it in a file {.file studies/<study>.R}: see {.fn run_simulations}."
    )),
    sep = "\n"
  )
  invisible(x)
}

## A task is named after its arguments, and compared by them in later sessions.
## A formula, a fitted model or a function is different in every session
check_plain_columns <- function(columns) {
  for (name in names(columns)) {
    column <- columns[[name]]
    one_kind <- is.factor(column) ||
      is.character(column) ||
      is.numeric(column) ||
      is.logical(column)
    if (!one_kind || !is.null(dim(column))) {
      cli::cli_abort(
        c(
          "{.code {name}} is {.obj_type_friendly {column}}, but an argument can only be text, numbers, {.val {TRUE}} and {.val {FALSE}}.",
          i = "Make it in the study's file, and give its name here as text."
        ),
        call = called_function()
      )
    }
  }
}
