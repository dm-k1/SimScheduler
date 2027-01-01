#' Make a method, with arguments to vary
#'
#' For `methods` in [simulation()], when you want to compare several values of an
#' argument of a method on the same datasets, such as the scale of a prior. Every
#' combination of the values is a method of its own.
#'
#' The values are filled in already in what `analyse` gets as `method`, so it
#' calls every method in the same way, such as `method(data)`. The results have
#' a column for each argument, which is `NA` for a method without it.
#'
#' The name of a method is its name in the list with these values, such as
#' `bayes_normal_scale0.5`. Two items of the list may have the same name when
#' the values differ. That is how you leave a combination out: one item with
#' `prior = "normal", scale = c(0.5, 1)` and one with `prior = "cauchy", scale =
#' 0.5`. See [studies] for what can be added later without
#' running everything again.
#'
#' @param .fn A function: the method. What `analyse` gives it comes first, and
#'   the values go to other arguments.
#' @param ... Arguments of `.fn`, each with the values to try, as in
#'   [create_task()]. An `NA` is not passed, so `.fn` uses its default.
#' @returns A method, for the list `methods`. In that list it needs a name.
#' @family running
#' @export
#' @examples
#' trimmed <- function(x, trim) mean(x, trim = trim)
#' create_method(trimmed, trim = c(0.1, 0.2))
#'
#' sample_of <- function(n) rnorm(n)
#' estimate <- function(data, method) {
#'   list(measured = data.frame(estimate = method(data)))
#' }
#' simulation(
#'   generate = sample_of,
#'   analyse = estimate,
#'   tasks = create_task(n = c(10, 50)),
#'   methods = list(
#'     trimmed = create_method(trimmed, trim = c(0.1, 0.2)),
#'     median = function(x) median(x)
#'   ),
#'   precision_measure = measure_count(500)
#' )
create_method <- function(.fn, ...) {
  if (missing(.fn) || !is.function(.fn)) {
    cli::cli_abort("The method must be a function, and not its name as text.")
  }
  settings <- list(...)
  given <- names(settings) %||% rep("", length(settings))
  if (!all(nzchar(given))) {
    cli::cli_abort(
      "Every argument needs a name, such as {.code scale = c(0.5, 1)}."
    )
  }
  if (anyDuplicated(given)) {
    cli::cli_abort(
      "The argument {.arg {given[duplicated(given)][1]}} is given twice."
    )
  }
  takes <- names(formals(args(.fn)))
  unknown <- if (!"..." %in% takes) setdiff(given, takes)
  if (length(unknown) > 0) {
    cli::cli_abort("The method has no argument {.arg {unknown}}.")
  }
  check_not_shortened(.fn, given, "The method")
  settings <- plan_combinations(settings)
  check_columns(settings)
  structure(list(fn = .fn, settings = settings), class = "simulation_method")
}

#' @export
print.simulation_method <- function(x, ...) {
  settings <- names(x$settings)
  text <- if (length(settings) == 0) {
    "A method without arguments of its own."
  } else {
    "A method with {nrow(x$settings)} combination{?s} of {.arg {settings}}."
  }
  cat(
    cli::format_message(c(
      text,
      i = "It goes in the list {.arg methods} of {.fn simulation}."
    )),
    sep = "\n"
  )
  invisible(x)
}


## ---- The list `methods` -----------------------------------------------------

## The argument `methods` as the engine uses it: a function per method, and a
## table with a row for each and a column for each setting. list(methods,
## settings, names). `names`: by the name of each, that of its item in the list,
## so without the settings
expand_methods <- function(methods) {
  check_methods(methods)
  if (is.null(methods)) {
    return(list(methods = NULL, settings = NULL, names = NULL))
  }
  # by position: two can have the same name, with other settings
  each <- unname(Map(expand_method, names(methods), methods))
  expanded <- do.call(c, lapply(each, `[[`, "methods"))
  check_method_names(names(expanded))
  tables <- lapply(each, `[[`, "settings")
  check_same_kind(tables)
  settings <- dplyr::bind_rows(tables)
  # not in the order of the list, so another one does not change saved work
  settings <- settings[sort(names(settings), method = "radix")]
  given <- rep(names(methods), lengths(lapply(each, `[[`, "methods")))
  list(
    methods = expanded,
    settings = settings,
    names = stats::setNames(given, names(expanded))
  )
}

## One item of that list: a function, or one with settings
expand_method <- function(name, method) {
  if (is.function(method)) {
    method <- list(fn = method, settings = plan_combinations(list()))
  }
  settings <- method$settings
  names <- vapply(
    seq_len(nrow(settings)),
    function(i) method_name(name, settings, i),
    ""
  )
  list(
    methods = stats::setNames(rep(list(method$fn), length(names)), names),
    settings = settings
  )
}

## bayes_normal_scale0.5: as the name of a task
method_name <- function(name, settings, i) {
  parts <- name_parts(without_na(settings[i, , drop = FALSE]))
  if (length(parts) == 0) {
    return(name)
  }
  paste0(name, "_", as_file_name(paste(parts, collapse = "_")))
}

## Each method is a function, or one with settings
check_methods <- function(methods) {
  if (is.null(methods)) {
    return(invisible())
  }
  is_method <- function(x) is.function(x) || inherits(x, "simulation_method")
  if (
    !is.list(methods) ||
      inherits(methods, "simulation_method") ||
      length(methods) == 0 ||
      !all(vapply(methods, is_method, NA)) ||
      !all(nzchar(names(methods) %||% ""))
  ) {
    cli::cli_abort(
      "{.arg methods} must be a list of functions with names. With arguments of its own, one is made by {.fn create_method}.",
      call = called_function()
    )
  }
}

## Each has a folder of its own
check_method_names <- function(names) {
  same <- duplicated(tolower(as_file_name(names)))
  if (any(same)) {
    cli::cli_abort(
      "Two of the {.arg methods} have the same name: {.val {names[same][1]}}.",
      call = called_function()
    )
  }
}

## A setting of several methods is one column of the results
check_same_kind <- function(tables) {
  columns <- do.call(c, lapply(tables, as.list))
  columns <- Filter(function(column) !all(is.na(column)), columns)
  kinds <- split(vapply(columns, typeof, ""), names(columns))
  mixed <- names(Filter(function(kind) length(unique(kind)) > 1, kinds))
  if (length(mixed) > 0) {
    cli::cli_abort(
      c(
        "The argument {.arg {mixed[1]}} is text in one method and a number, or {.val {TRUE}} or {.val {FALSE}}, in another.",
        i = "Both would be in one column of the results. Give one of them another name."
      ),
      call = called_function()
    )
  }
}


## ---- One method in a run ----------------------------------------------------

## The function that `analyse` gets. The settings are not in it when the code is
## compared: they are arguments of the task
fill_in <- function(fn, settings) {
  if (length(settings) == 0) {
    return(fn)
  }
  function(...) call_with(fn, c(list(...), settings))
}

## The arguments of a task that belong to its method, and not to generate or
## analyse
of_the_method <- function(fns) {
  if (!is.null(fns$method)) c("method", names(fns$settings))
}
