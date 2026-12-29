## =====================================================================
##  The study's functions (R): loading them, and checking that they fit the plan
## =====================================================================

## What one task runs: list(generate, analyse, method), `method` only with
## `methods`. A method in the list is a function of its own, so a change in one
## says nothing about the others.
functions_of <- function(row, functions) {
  list(
    generate = functions[[row$generate]],
    analyse = functions[[row$analyse]],
    method = if (!is.na(row$methods)) functions[[row$methods]][[row$arg_method]]
  )
}

## The target that a `target_type` stands for: see new_target(). A study's own
## mcse() comes before the one of this package; a count is always one
target_of <- function(target_type, functions) {
  own <- if (target_type != "count") functions[[target_type]]
  if (is.function(own)) {
    new_target(own, own = TRUE)
  } else {
    built_in_targets[[target_type]]
  }
}

## The arguments a function has, of those that are there
arguments_for <- function(fn, arguments) {
  takes <- names(formals(fn))
  if ("..." %in% takes) {
    takes <- c(takes, setdiff(names(arguments), "dataset"))
  }
  arguments[names(arguments) %in% takes]
}

## The plan with a row per method: `methods` names a list in the study, and each
## of them becomes the argument `method`. `task` stays that of the plan's row;
## `id` is unique
with_methods <- function(plan, functions) {
  rows <- lapply(seq_len(nrow(plan)), function(i) {
    row <- plan[i, ]
    if (is.na(row$methods)) {
      row$id <- row$task
      return(row)
    }
    methods <- names_of_methods(as.character(row$methods), functions)
    row <- row[rep(1, length(methods)), ]
    row$arg_method <- methods
    row$id <- file.path(row$task, as_file_name(methods))
    row
  })
  dplyr::bind_rows(rows)
}

## The names in the study's list `name`. Each is a function, with a folder of
## its own
names_of_methods <- function(name, functions) {
  methods <- get0(name, functions, inherits = FALSE)
  are_functions <- is.list(methods) && all(vapply(methods, is.function, NA))
  if (
    !are_functions ||
      length(methods) == 0 ||
      !all(nzchar(names(methods) %||% ""))
  ) {
    cli::cli_abort(
      "The study needs {.code {name}}, a list of functions with names.",
      call = called_function()
    )
  }
  if (anyDuplicated(tolower(as_file_name(names(methods))))) {
    cli::cli_abort(
      "Two methods in {.code {name}} have the same name.",
      call = called_function()
    )
  }
  names(methods)
}

## Before anything runs: do the functions take what the plan gives them?
check_task_arguments <- function(fns, given, task) {
  takes <- list(
    generate = names(formals(fns$generate)),
    analyse = names(formals(fns$analyse))
  )
  if ("method" %in% takes$generate && !is.null(fns$method)) {
    cli::cli_abort(
      "{task}: the function in {.code generate} must not depend on {.arg method}.",
      call = called_function()
    )
  }
  if (!"data" %in% takes$analyse) {
    cli::cli_abort(
      "{task}: the function in {.code analyse} needs an argument {.arg data}.",
      call = called_function()
    )
  }
  both <- unlist(takes)
  extra <- if (!"..." %in% both) setdiff(given, both)
  if (length(extra) > 0) {
    cli::cli_abort(
      "{task}: neither function has an argument {.arg {extra}}.",
      call = called_function()
    )
  }
  check_values_given(fns$generate, given, task)
  check_values_given(fns$analyse, c("data", given), task)
}

## Can the function be called with what the plan has? `given`: all of it, also
## what the function does not take
check_values_given <- function(fn, given, task) {
  takes <- names(formals(fn))
  no_default <- vapply(
    formals(fn),
    function(x) is.name(x) && !nzchar(as.character(x)),
    NA
  )
  lacking <- setdiff(takes[no_default], c(given, "dataset", "..."))
  if (length(lacking) > 0) {
    cli::cli_abort(
      "{task}: the plan has no value for the argument {.arg {lacking}}.",
      call = called_function()
    )
  }
  check_not_shortened(fn, given, task)
}

## With `...`, R takes `n` for an argument that begins with it, such as
## `n_draws`, and says nothing
check_not_shortened <- function(fn, given, task) {
  takes <- names(formals(fn))
  if (!"..." %in% takes) {
    return(invisible())
  }
  before_dots <- takes[seq_len(match("...", takes) - 1)]
  can_be_taken <- setdiff(before_dots, given)
  for (name in setdiff(given, takes)) {
    longer <- can_be_taken[startsWith(can_be_taken, name)]
    if (length(longer) > 0) {
      cli::cli_abort(
        c(
          "{task}: R would use the argument {.arg {name}} of the plan as {.arg {longer[1]}}, because the function has {.arg ...}.",
          i = "Give one of them another name."
        ),
        call = called_function()
      )
    }
  }
}

## A study's functions, in an environment of their own. They find the master
## seed there as `master_seed`.
load_study <- function(plan_file, seed = 0) {
  file <- study_file_of(plan_file)
  functions <- new.env(parent = globalenv())
  functions$master_seed <- as.integer(seed)
  sys.source(file, functions, keep.source = FALSE)
  plan <- read_plan(plan_file)
  check_functions_there(plan, functions, file, plan_file)
  check_targets(plan, functions, file)
  each <- with_methods(plan, functions)
  for (i in seq_len(nrow(each))) {
    fns <- functions_of(each[i, ], functions)
    check_task_arguments(fns, names(arguments_of(each, i)), each$task[i])
  }
  functions
}

study_file_of <- function(plan_file) {
  file.path(
    dirname(dirname(plan_file)),
    "studies",
    sub("csv$", "R", basename(plan_file))
  )
}

check_functions_there <- function(plan, functions, file, plan_file) {
  own_targets <- setdiff(plan$target_type, names(built_in_targets))
  for (name in unique(c(plan$generate, plan$analyse, own_targets))) {
    if (!is.function(functions[[name]])) {
      cli::cli_abort(
        "{.file {file}} needs a function {.code {name}()}, for {.file {plan_file}}.",
        call = called_function()
      )
    }
  }
}

## A study's own target function gets the results and the target
check_targets <- function(plan, functions, file) {
  for (name in unique(plan$target_type)) {
    target <- target_of(name, functions)
    if (target$own && length(formals(target$measure)) != 2) {
      cli::cli_abort(
        c(
          "{.file {file}}: {.code {name}()} must take {.code (results, target)}, because the plan has {.code target_type} {name}.",
          i = if (name == "mcse") {
            "For the usual MCSE, give your function another name."
          }
        ),
        call = called_function()
      )
    }
  }
}
