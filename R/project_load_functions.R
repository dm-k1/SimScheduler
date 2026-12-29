## =====================================================================
##  The study's functions (R): loading them, and checking that they fit the plan
## =====================================================================

## What one task runs: list(generate, analyse, method), `method` only with `methods`. A method in
## the list is a function of its own, so a change in one says nothing about the others.
functions_of <- function(row, functions) {
  list(
    generate = functions[[row$generate]],
    analyse = functions[[row$analyse]],
    method = if (!is.na(row$methods)) functions[[row$methods]][[row$arg_method]]
  )
}

## The target that a `target_type` stands for: see new_target(). A study's own mcse() comes before
## the one of this package; a count is always one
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

## The plan with a row per method: `methods` names a list in the study, and each of them
## becomes the argument `method`. `task` stays that of the plan's row; `id` is unique
with_methods <- function(plan, functions) {
  rows <- lapply(seq_len(nrow(plan)), function(i) {
    row <- plan[i, ]
    row$id <- row$task
    if (is.na(row$methods)) {
      return(row)
    }
    methods <- get0(as.character(row$methods), functions, inherits = FALSE)
    are_functions <- is.list(methods) && all(vapply(methods, is.function, NA))
    if (
      !are_functions ||
        length(methods) == 0 ||
        !all(nzchar(names(methods) %||% ""))
    ) {
      stop(
        "The study needs `",
        row$methods,
        "`, a list of functions with names",
        call. = FALSE
      )
    }
    methods <- names(methods)
    row <- row[rep(1, length(methods)), ]
    row$arg_method <- methods
    row$id <- file.path(row$task, as_file_name(methods))
    if (anyDuplicated(tolower(row$id))) {
      stop(
        "Two methods in `",
        row$methods[1],
        "` have the same name",
        call. = FALSE
      )
    }
    row
  })
  dplyr::bind_rows(rows)
}

## Before anything runs: do the functions take what the plan gives them?
check_task_arguments <- function(fns, given, task) {
  takes <- list(
    generate = names(formals(fns$generate)),
    analyse = names(formals(fns$analyse))
  )
  if ("method" %in% takes$generate && !is.null(fns$method)) {
    stop(
      task,
      ": the function in `generate` must not depend on `method`",
      call. = FALSE
    )
  }
  if (!"data" %in% takes$analyse) {
    stop(
      task,
      ": the function in `analyse` needs an argument data",
      call. = FALSE
    )
  }
  both <- unlist(takes)
  extra <- if (!"..." %in% both) setdiff(given, both)
  if (length(extra) > 0) {
    stop(
      task,
      ": neither function has an argument ",
      toString(extra),
      call. = FALSE
    )
  }
  check_arguments(fns$generate, intersect(given, takes$generate), task)
  check_arguments(fns$analyse, c("data", intersect(given, takes$analyse)), task)
}

check_arguments <- function(fn, given, task) {
  takes <- names(formals(fn))
  extra <- if (!"..." %in% takes) setdiff(given, takes)
  no_default <- vapply(
    formals(fn),
    function(x) is.name(x) && !nzchar(as.character(x)),
    NA
  )
  lacking <- setdiff(takes[no_default], c(given, "dataset", "..."))
  if (length(extra) > 0) {
    stop(
      task,
      ": the function has no argument ",
      toString(extra),
      call. = FALSE
    )
  }
  if (length(lacking) > 0) {
    stop(
      task,
      ": the plan has no value for the argument ",
      toString(lacking),
      call. = FALSE
    )
  }
}

## A study's functions, in an environment of their own. They find the master seed
## there as `master_seed`.
load_study <- function(plan_file, seed = 0) {
  file <- file.path(
    dirname(dirname(plan_file)),
    "studies",
    sub("csv$", "R", basename(plan_file))
  )
  functions <- new.env(parent = globalenv())
  functions$master_seed <- as.integer(seed)
  sys.source(file, functions, keep.source = FALSE)
  plan <- read_plan(plan_file)
  own_targets <- setdiff(plan$target_type, names(built_in_targets))
  for (name in unique(c(plan$generate, plan$analyse, own_targets))) {
    if (!is.function(functions[[name]])) {
      stop(
        file,
        " needs a function ",
        name,
        "(), for ",
        plan_file,
        call. = FALSE
      )
    }
  }
  for (name in unique(plan$target_type)) {
    target <- target_of(name, functions)
    if (target$own && length(formals(target$measure)) != 2) {
      stop(
        file,
        ": ",
        name,
        "() must take (results, target), because the plan has `target_type` ",
        name,
        if (name == "mcse") {
          ". For the usual MCSE, give your function another name"
        },
        call. = FALSE
      )
    }
  }
  each <- with_methods(plan, functions)
  for (i in seq_len(nrow(each))) {
    fns <- functions_of(each[i, ], functions)
    check_task_arguments(fns, names(arguments_of(each, i)), each$task[i])
  }
  functions
}
