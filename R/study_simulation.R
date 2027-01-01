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
#' sample_of <- function(shape, n) ...
#' t_interval <- function(data) ...
#' coverage_table <- function(results) ...
#'
#' simulation(
#'   design = create_design(shape = c("normal", "skewed"), n = c(10, 50)),
#'   generate = sample_of,
#'   analyse = t_interval,
#'   stop_rule = mcse_of_means,
#'   target = 0.015,
#'   first_datasets = 100,
#'   batch = 50,
#'   summarise = coverage_table
#' )
#' ```
#'
#' [run_simulations()] runs it. The folders `batches/`, `progress/` and
#' `results/` come next to `studies/`.
#'
#' @section The plan:
#' What runs and until when can be apart from the functions, in a table with a
#' row per task: the design, with a column for each setting. The functions stay in
#' the study, because a table has no code. There are three ways to give it, and they give the same results:
#'
#' * **In a CSV file**, for a study that lasts. `plan/<study>.R` makes it with
#'   [create_plan()] and [write_plan()]. A study without a `design` uses that
#'   file; for another place, give its path: `simulation(plan = "...")`. Git then
#'   shows which rows changed, and a new target leaves the study's file as it
#'   was. Only the CSV counts, so run the R file again after a change in it.
#' * **As a table in R:** `simulation(plan = create_plan(...))`.
#' * **Inside `simulation()`**, with `design`, `target` and the others, for a
#'   small study in one file.
#'
#' A change from one to another keeps the saved batches. The plan that the
#' results were made with is saved next to them, in
#' `results/versions/<study>_plan.csv`.
#'
#' @section The design:
#' What you vary. Make it with [create_design()]: a row is one kind of dataset,
#' and a column an argument of `generate`, `analyse` or both. Each of them gets
#' the columns that it has an argument for, and `dataset`, the number of the
#' dataset, if it has an argument with that name.
#'
#' * An `NA` is not passed, so the function's default counts.
#' * A column that begins with `label_` is only for the results tables:
#'   `label_criterion` is the column `criterion` there.
#' * Methods that are compared on the same datasets do not get rows of their
#'   own: see below. Kinds of data that need other arguments are easier to read
#'   as two studies.
#'
#' Only the functions and their arguments decide what a dataset is. The labels
#' and how many datasets run can change without making saved results invalid.
#'
#' @section The functions:
#' **`generate`** makes one dataset, in any form.
#'
#' **`analyse`** gets it as `data`, and returns a list:
#'
#' * `measured`: a data frame with what must become precise enough. Columns with
#'   text say what a number belongs to, such as the name of a slope.
#' * `other`: a data frame with as many rows, with what is only saved, such as
#'   diagnostics. May be left out. It is not used to decide when a task stops.
#'
#' Their columns need other names than the columns of the design, `method` and
#' the settings of the methods (with `methods`), `task`, `dataset`, `master_seed` and `error`: the results get
#' those from the design and from SimScheduler. A name that is taken is an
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
#' `measured`, `other`, `dataset`, `task` and the columns of the design, and
#' also the datasets that failed: see below.
#'
#' @section Datasets that fail:
#' When `generate`, `analyse` or a method gives an error, that dataset failed.
#' Others take its place, so it never counts for the stopping rule. It stays in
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
#' same rows of the design, the same data and as many datasets. That is why
#' methods have an argument of their own, and are not a column of the design.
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
#' * **A method that fails too often** sets the whole task aside, with all its
#'   methods: see `max_failed` in [run_simulations()].
#' * **A method can be added or changed** later, and only that one has to run.
#'   Every task is saved for each method apart, so a change in one method leaves
#'   the others as they are. When `generate` or `analyse` changes, everything has
#'   to run again.
#'
#' The results have a column `method`, with its name in the list.
#'
#' When a method has settings to compare, make it with [create_method()]. Every
#' combination is then a method:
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
#' * `analyse` still calls `method(data)`: the settings are filled in. Only the
#'   method gets them, and not `generate` or `analyse`.
#' * The name has the settings in it, such as `bayes_normal_scale0.5`. The
#'   results also have a column for each setting, `NA` for a method without it,
#'   so you can plot an estimate by the design and a setting.
#' * New values can be added later, and only those run. A new setting changes the
#'   names, so that method runs again, except where the setting is `NA`.
#' * Use settings for other values in the same code, and separate methods for
#'   other code, such as `fit_normal()` and `fit_cauchy()`. A change in a function
#'   is a change for all its settings.
#' * The data are made again for every combination. When that is slow and the
#'   method is quick, let one method return a row for each setting in `measured`.
#'
#' @section The stopping rule:
#' A task stops when its results are precise enough. For that, `simulation()`
#' gets
#'
#' * `stop_rule`: a function that measures how precise the results are, such as
#'   [mcse_of_means()] for the Monte Carlo standard error (MCSE) of every mean,
#' * `target`: what that should be at most,
#' * `first_datasets`: how many datasets run before it is measured.
#'
#' For anything else than a mean, write the function yourself. It gets the
#' results, and gives one number, or one for each method or other quantity. A
#' smaller number is more precise, and the least precise one decides:
#'
#' ```
#' mcse_of_median <- function(results) {
#'   1.25 * sd(results$value) / sqrt(nrow(results))
#' }
#' ```
#'
#' Its `results` has the columns of `measured`, with `task`, `method`, `dataset`
#' and the arguments, and nothing else. Using another column, such as one of
#' `other`, is an error: put it in `measured` if the precision needs it.
#'
#' If the quantities need different targets, give the function an argument
#' `target` too. It gets the `target` of `simulation()`, and returns a data
#' frame with the columns `precision` and `target`, and a row per quantity. Here
#' a mean is precise enough when its MCSE is at most `target` times the mean:
#'
#' ```
#' relative_mcse <- function(results, target) {
#'   by_method <- split(results$value, results$method)
#'   data.frame(
#'     precision = sapply(by_method, function(x) sd(x) / sqrt(length(x))),
#'     target = target * abs(sapply(by_method, mean))
#'   )
#' }
#' ```
#'
#' @section How many datasets:
#' If a task is not precise enough, `datasets_needed` says how many datasets
#' would be, and the largest number counts. They run in whole batches, at least
#' one, and then it is measured again. You can normally leave this argument out:
#' [needed_for_mcse()] is right for every precision that halves with four times
#' the datasets, as an MCSE does. For another one, give a function of
#' `(mcse_now, mcse_target, datasets_now)`. It is called for each quantity
#' apart.
#'
#' For a fixed number of datasets, give that number, and no stopping rule:
#' `datasets_needed = 500`.
#'
#' Stopping on the precision you measured has a small price: results that look
#' precise by chance stop earlier. Take `first_datasets` large enough for a fair
#' estimate of the SD.
#'
#' @section Seeds:
#' Every dataset has one seed, made from the master seed of [run_simulations()],
#' the name of the `generate` function, the arguments that it gets with their
#' values, and the dataset's number. R's generator starts there, so
#' everything random in the dataset follows from it, whatever the size of the
#' batches. So the same dataset always gives the same numbers, and can be made
#' again on its own with [rerun_datasets()].
#'
#' The order in which you write arguments, settings, methods or rows does not
#' change the seeds, and neither does the name of the study. Renaming the
#' `generate` function or one of its arguments does: that gives other random
#' numbers.
#'
#' Two things get the same data, which is good to compare them, but they are not
#' independent:
#' * Rows that differ only in an argument that `generate` does not have, such as
#'   the `alpha` of a test. With `...`, `generate` gets every argument, so then
#'   they differ.
#' * Studies with the same `generate` function, arguments and master seed. For
#'   independent data, give [run_simulations()] another `seed`.
#'
#' The analysis starts at a seed of its own, made from the dataset's seed and the
#' name of the method with its settings. A `stop_rule` and `summarise` that draw
#' random numbers have a seed too, so they give the same answer every time. The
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

#' What a study varies
#'
#' `create_design()` makes a row for every combination of the values you give
#' it. For rows that do not combine, make a design of each and put them together
#' with [rbind()], or [dplyr::bind_rows()] when they have other columns. Any
#' data frame will do.
#'
#' A design holds only text, numbers, `TRUE` and `FALSE`. A formula, a model or
#' a function is an error: make it in the study's file, and give its name. So is
#' a number that is almost whole, because a calculation such as `0.29 * 100`
#' gives 28.999999999999996, and [rnorm()] then makes 28 numbers: use
#' `round(0.29 * 100)`.
#'
#' @param ... The arguments of the study's functions, each with one or more
#'   values, such as `n = c(50, 200)` for two rows, and columns `label_...` for
#'   the results tables; see [studies].
#' @returns A data frame. The first column changes slowest.
#' @family running
#' @export
#' @examples
#' create_design(shape = c("normal", "skewed"), n = c(10, 50))
#'
#' rbind(
#'   create_design(prior = c("wide", "narrow"), n = 50, k = 3),
#'   create_design(prior = c("wide", "narrow"), n = 200, k = 8)
#' )
create_design <- function(...) {
  columns <- list(...)
  if (length(columns) == 0) {
    return(data.frame(row.names = 1L)) # one task, without arguments
  }
  if (is.null(names(columns)) || !all(nzchar(names(columns)))) {
    cli::cli_abort(
      "Everything in {.fn create_design} needs a name, such as {.code n = c(50, 200)}."
    )
  }
  check_plain_columns(columns)
  # the first column changes slowest
  rows <- rev(expand.grid(
    rev(columns),
    KEEP.OUT.ATTRS = FALSE,
    stringsAsFactors = FALSE
  ))
  plain_design(rows)
}

#' Describe a simulation study
#'
#' The end of a study's file: what to run, with which functions, and until when.
#' It runs nothing: [run_simulations()] does. A mistake that can be seen without
#' running, such as an argument that no function has, is an error right away.
#' What the functions get and return is in [studies].
#'
#' @param design What you vary: a data frame, see [create_design()]. Give this
#'   and the numbers below, or a `plan`.
#' @param generate,analyse The functions that make one dataset and analyse it.
#'   `generate` needs a name of its own, because the seeds are made from it.
#' @param stop_rule A function that measures how precise the results are:
#'   [mcse_of_means()], or one of the study. See [studies].
#' @param target How small that must be.
#' @param first_datasets How many datasets run before the first measurement.
#' @param batch How many datasets one worker does at a time. Take more when a
#'   dataset takes less than a second.
#' @param datasets_needed How many datasets are needed in all: a function, that
#'   you can normally leave out, or a fixed number instead of a stopping rule.
#'   See [studies].
#' @param summarise A function of all results, that makes the results tables.
#' @param methods Methods to compare when all the rest must stay the same: a
#'   list of functions with names, or of what [create_method()] gives when a
#'   method has settings. Each gets the same datasets, on its own worker. See
#'   [studies].
#' @param smoke What `mode = "smoke"` and `"dry"` try, when that is not
#'   everything: a list with one or more of these. The rest stays as it is.
#'   * `rows`: which rows of the design, as a list of columns with the values to
#'     try, such as `list(n = 50)`. With several columns a row must match all.
#'   * `methods`: the names of the methods, with their settings, such as
#'     `"bayes_scale0.5"`.
#'   * `batches`: how many datasets each batch has, `c(2, 1)` by default: for
#'     every task a batch of two and a batch of one. A spread can need a few more
#'     datasets than a mean.
#' @param drop_failed Leave the datasets that failed out of what `summarise`
#'   gets? They are always in the saved results. See [studies].
#'
#' `target`, `first_datasets`, `batch` and a fixed number are one number for all
#' rows of the design, or one per row.
#' @param plan The design, all these numbers, `smoke` and `drop_failed` in one
#'   table, instead of the arguments with those names. Leave out both `plan` and `design` for the CSV
#'   file `plan/<study>.csv` in the project folder. Or give the path of another
#'   CSV file, seen from the working folder, or what [create_plan()] gives.
#' @returns A list that describes the study.
#' @family running
#' @export
#' @examples
#' sample_of <- function(n) rnorm(n)
#' mean_of <- function(data) list(measured = data.frame(mean = mean(data)))
#'
#' simulation(
#'   design = create_design(n = c(10, 50)),
#'   generate = sample_of,
#'   analyse = mean_of,
#'   stop_rule = mcse_of_means,
#'   target = 0.05,
#'   first_datasets = 20
#' )
#'
#' # a fixed number of datasets
#' simulation(
#'   design = create_design(n = c(10, 50)),
#'   generate = sample_of,
#'   analyse = mean_of,
#'   datasets_needed = 500
#' )
simulation <- function(
  design,
  generate,
  analyse,
  stop_rule = NULL,
  target = NULL,
  first_datasets = NULL,
  batch = if (is.numeric(datasets_needed)) 1 else first_datasets,
  datasets_needed = needed_for_mcse,
  summarise = NULL,
  methods = NULL,
  smoke = list(),
  drop_failed = FALSE,
  plan = NULL
) {
  if (missing(design) && is.null(plan)) {
    plan <- plan_of_study()
  }
  if (missing(design) && is.null(plan)) {
    cli::cli_abort(
      "Give a {.arg design} or a {.arg plan}. Only in the file of a study can both be left out: then it is {.file plan/<study>.csv}."
    )
  }
  if (!is.null(plan)) {
    check_only_in_plan(c(
      design = !missing(design),
      target = !is.null(target),
      first_datasets = !is.null(first_datasets),
      batch = !missing(batch),
      datasets_needed = is.numeric(datasets_needed),
      smoke = !missing(smoke),
      drop_failed = !missing(drop_failed)
    ))
    plan <- plan_given(plan)
    design <- plan$design
    target <- plan$target
    first_datasets <- plan$first_datasets
    datasets_needed <- plan$datasets_needed %||% datasets_needed
    batch <- plan$batch %||% batch
    smoke <- plan$smoke
    drop_failed <- plan$drop_failed
  }
  stopping <- stopping_rule(
    stop_rule,
    name_in_code(substitute(stop_rule)) %||% "stop_rule",
    target,
    first_datasets,
    batch,
    datasets_needed
  )
  expanded <- expand_methods(methods)
  described <- structure(
    list(
      design = design,
      generate = generate,
      analyse = analyse,
      stopping = stopping,
      summarise = summarise,
      methods = expanded$methods,
      method_names = expanded$names,
      settings = expanded$settings,
      smoke = smoke,
      drop_failed = drop_failed,
      names = list(
        generate = name_in_code(substitute(generate)),
        analyse = name_in_code(substitute(analyse)) %||% "analyse",
        summarise = name_in_code(substitute(summarise)) %||% "summarise"
      )
    ),
    class = "simulation"
  )
  check_simulation(described)
  # for load_study(): to make it again with stand-ins
  attr(described, "again") <- list(call = sys.call(), env = parent.frame())
  if (!is.null(being_loaded$found)) {
    being_loaded$found <- c(being_loaded$found, list(described))
  }
  described
}

## When a task stops, from the arguments of simulation(). `measure`: NULL for a
## fixed number of datasets, which is then the `target`
stopping_rule <- function(rule, name, target, first, batch, needed) {
  wrong <- function(text) {
    cli::cli_abort(text, call = called_function(), .envir = parent.frame())
  }
  rule_parts <- list(stop_rule = rule, target = target, first_datasets = first)
  fixed <- is.numeric(needed)
  check_numbers_given(!vapply(rule_parts, is.null, NA), fixed)
  if (fixed) {
    check_numbers(needed, "datasets_needed", whole = TRUE)
  } else {
    if (!takes_arguments(needed, 3)) {
      wrong(
        "{.arg datasets_needed} must be a number, or a function of {.code (mcse_now, mcse_target, datasets_now)}."
      )
    }
    if (!is.function(rule) || !takes_arguments(rule, 1, "target")) {
      wrong(
        "{.arg stop_rule} must be a function of {.code (results)} or {.code (results, target)}."
      )
    }
    check_numbers(target, "target")
    # one dataset has no spread
    least <- if (identical(rule, mcse_of_means)) 2 else 1
    check_numbers(first, "first_datasets", whole = TRUE, least = least)
  }
  check_numbers(batch, "batch", whole = TRUE)
  list(
    measure = rule,
    name = if (fixed) "fixed number" else name,
    needed = if (!fixed) needed,
    target = as.double(if (fixed) needed else target),
    first = as.double(first %||% NA),
    batch = as.double(batch)
  )
}

## Either a fixed number of datasets or a whole stopping rule. `given`: which
## parts of the rule are there, by name
check_numbers_given <- function(given, fixed) {
  if (fixed && any(given)) {
    cli::cli_abort(
      c(
        "{.arg datasets_needed} is a fixed number of datasets, so it cannot go with {.arg {names(given)[given]}}.",
        i = "Leave out one of the two."
      ),
      call = called_function()
    )
  }
  if (!fixed && !all(given)) {
    cli::cli_abort(
      c(
        "{.arg {names(given)[!given]}} {?is/are} missing.",
        i = "To stop when the results are precise enough, give {.arg {names(given)}}.",
        i = "For a fixed number of datasets, give only that: {.code datasets_needed = 500}."
      ),
      call = called_function()
    )
  }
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
  target <- toString(unique(x$stopping$target))
  # nolint next: object_usage_linter. In the message.
  until <- if (is.null(x$stopping$measure)) {
    paste(target, "datasets each")
  } else {
    paste0(x$stopping$name, "() is at most ", target)
  }
  cat(
    cli::format_message(c(
      "A simulation with {nrow(plan)} task{?s}{each}, until {until}:",
      " " = "{x$names$generate}() and then {x$names$analyse}()",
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
          "{.code {name}} is {.obj_type_friendly {column}}, but a design holds only text, numbers, {.val {TRUE}} and {.val {FALSE}}.",
          i = "Make it in the study's file, and give its name here as text."
        ),
        call = called_function()
      )
    }
  }
}
