## =====================================================================
##  Is a plan right, and what is in it? It can come from create_plan(), from a
##  CSV file or from the user's own hands
## =====================================================================

## The plan with its defaults filled in, or an error. All that can be seen
## without the functions
plan_check <- function(plan) {
  wrong <- function(text) {
    cli::cli_abort(text, call = called_function(), .envir = parent.frame())
  }
  check_columns(plan)
  plan <- plain_design(plan)
  for (name in c("task", "generate", "precision_measure", "target")) {
    if (!name %in% names(plan)) {
      wrong(c(
        "The plan has no column {.code {name}}.",
        i = "Make it with {.fn create_plan}."
      ))
    }
    if (anyNA(plan[[name]])) {
      wrong(
        "{.code {name}} in the plan is empty in row {which(is.na(plan[[name]]))[1]}."
      )
    }
  }
  for (name in intersect(
    c("generate", "analyse", "precision_measure"),
    names(plan)
  )) {
    if (!is.character(plan[[name]]) && !all(is.na(plan[[name]]))) {
      wrong("{.code {name}} in the plan must be the name of a function.")
    }
  }
  check_numbers(plan$task, "task", whole = TRUE)
  check_column_names(plan)
  plan <- plan_numbers(plan)
  if ("max_failed_datasets" %in% names(plan)) {
    plan$max_failed_datasets <- max_failed_of(plan)
    check_max_failed(plan$max_failed_datasets)
  }
  drop_failed_from(plan)
  plan_whole_study(plan)
}

## What holds for the whole study is the same in every row. As text, because a
## study called 2026 is read as a number. Without the empty columns
plan_whole_study <- function(plan) {
  for (name in intersect(whole_study, names(plan))) {
    values <- unique(as.character(plan[[name]]))
    if (length(values) > 1) {
      cli::cli_abort(
        "{.code {name}} in the plan must be the same in every row.",
        call = called_function()
      )
    }
    plan[[name]] <- if (!is.na(values)) rep(values, nrow(plan))
  }
  plan
}

whole_study <- c("study", "rfile", "methods", "summarise")

check_column_names <- function(plan) {
  twice <- names(plan)[duplicated(names(plan))]
  if (length(twice) > 0) {
    cli::cli_abort(
      "The plan has two columns {.code {twice[1]}}.",
      call = called_function()
    )
  }
  functions <- unique(c(plan$generate, plan$analyse))
  arguments <- paste0("arg_", functions[!is.na(functions)], "_")
  known <- names(plan) %in%
    plan_options |
    startsWith(names(plan), "label_") |
    vapply(names(plan), function(name) any(startsWith(name, arguments)), NA)
  if (!all(known)) {
    # nolint next: object_usage_linter. In the message.
    options <- plan_options
    cli::cli_abort(
      c(
        "The plan has a column {.code {names(plan)[!known][1]}}, which is no option and no argument of its functions.",
        i = "An argument has a column such as {.code {arguments[1]}n}.",
        i = "The options are {.code {options}}."
      ),
      call = called_function()
    )
  }
}

## The numbers, with what is used for an empty one
plan_numbers <- function(plan) {
  counted <- plan$precision_measure == "measure_count"
  first <- as.double(plan$first_datasets %||% NA)
  first <- rep_len(first, nrow(plan))
  first[is.na(first)] <- ifelse(counted, 0, 100)[is.na(first)]
  batch <- rep_len(plan$batch %||% NA, nrow(plan))
  batch[is.na(batch)] <- 50
  check_numbers(plan$target, "target")
  if (any(counted)) {
    check_numbers(plan$target[counted], "target", whole = TRUE)
  }
  check_numbers(batch, "batch", whole = TRUE)
  if (!all(counted)) {
    check_first(first[!counted], plan$precision_measure[!counted])
  }
  plan$first_datasets <- first
  plan$batch <- as.double(batch)
  without_first(plan, counted)
}

## One dataset has no spread
check_first <- function(first, measures) {
  check_numbers(first, "first_datasets", whole = TRUE)
  usual <- measures == "measure_mcse"
  if (any(usual)) {
    check_numbers(first[usual], "first_datasets", whole = TRUE, least = 2)
  }
}

## A fixed number has no first datasets, so there another number does nothing
without_first <- function(plan, counted) {
  given <- counted & plan$first_datasets != 0
  if (any(given & plan$first_datasets > plan$target)) {
    cli::cli_abort(
      "{.arg first_datasets} is larger than the number in {.fn measure_count}.",
      call = called_function()
    )
  }
  if (any(given)) {
    cli::cli_warn(
      "{.arg first_datasets} does nothing with {.fn measure_count}: you can leave it out."
    )
    plan$first_datasets[given] <- 0
  }
  plan
}


usual_max_failed <- 5

## Per row, with the usual number for an empty cell and without the column
max_failed_of <- function(plan) {
  most <- rep_len(plan$max_failed_datasets %||% NA, nrow(plan))
  most[is.na(most)] <- usual_max_failed
  most
}

check_max_failed <- function(x, name = "max_failed_datasets") {
  if (!rlang::is_integerish(x, finite = TRUE) || any(x < 0)) {
    cli::cli_abort(
      "{.arg {name}} must be a whole number, 0 or more.",
      call = called_function()
    )
  }
}


## ---- With the functions -----------------------------------------------------

## Every argument of a setting is one of its `generate` function
plan_check_arguments <- function(name, fn, given) {
  takes <- names(formals(fn))
  extra <- if (!"..." %in% takes) setdiff(given, takes)
  if (length(extra) > 0) {
    cli::cli_abort(
      c(
        "{.fn {name}} has no argument {.arg {extra}}.",
        i = "Every argument of a task is one of the function in {.arg generate}.",
        i = "Is it only for the analysis? Then give it in {.fn create_analysis}."
      ),
      call = called_function()
    )
  }
}

## What a plan names: a function, or with `mode` "list" a list of them. `file`:
## the R file that `env` was read from. Then the global variables of the session
## do not count
plan_function <- function(
  name,
  env,
  column,
  mode = "function",
  file = NULL
) {
  while (!identical(env, emptyenv())) {
    hidden <- identical(env, globalenv()) && !is.null(file)
    if (!hidden && exists(name, env, mode = mode, inherits = FALSE)) {
      return(get(name, env, mode = mode, inherits = FALSE))
    }
    env <- parent.env(env)
  }
  # nolint next: object_usage_linter. In the message.
  what <- if (mode == "function") "{.fn {name}}" else "{.code {name}}"
  cli::cli_abort(
    c(
      paste("There is no", mode, what, "for {.arg {column}}."),
      i = if (is.null(file)) {
        "It must be there where you call this, or in the file in {.arg rfile}."
      } else {
        "It must be in {.file {file}}."
      }
    ),
    call = called_function()
  )
}

## The arguments of `generate` and the labels of a plan with short names:
## arg_make_data_n is `n`. `simulation`: with the functions, by name
plan_design <- function(plan, simulation) {
  design <- list()
  for (column in plan_arguments(plan)) {
    belongs <- argument_of(column, simulation)
    if (belongs$role != "generate") {
      next
    }
    values <- plan[[column]]
    here <- plan$generate == belongs$fn
    check_only_here(values, here, column, "generate")
    so_far <- design[[belongs$name]]
    if (!is.null(so_far)) {
      plan_check_kind(list(so_far, values), belongs$name)
      values <- ifelse(here, values, so_far)
    }
    design[[belongs$name]] <- values
  }
  labels <- names(plan)[startsWith(names(plan), "label_")]
  design <- c(design, as.list(plan[labels]))
  if (length(design) == 0) {
    return(data.frame(row.names = seq_len(nrow(plan))))
  }
  as.data.frame(design, optional = TRUE)
}

plan_arguments <- function(plan) names(plan)[startsWith(names(plan), "arg_")]

## A value is only there for the rows with its function. `role`: generate or
## analyse
check_only_here <- function(values, here, column, role) {
  if (any(!is.na(values[!here]))) {
    cli::cli_abort(
      "The plan has a value for {.code {column}} in row {which(!here & !is.na(values))[1]}, but {.code {role}} is another function there.",
      call = called_function()
    )
  }
}

## Of which function is arg_make_data_n: n of make_data(), or data_n of make()?
## list(role, fn, name). `role`: generate or analyse
argument_of <- function(column, simulation) {
  fns <- c(simulation$generate, simulation$analyse)
  roles <- rep(
    c("generate", "analyse"),
    c(length(simulation$generate), length(simulation$analyse))
  )
  long <- paste0("arg_", names(fns), "_")
  fits <- startsWith(column, long)
  name <- substring(column, nchar(long) + 1)
  takes <- vapply(
    seq_along(fns),
    function(i) any(c(name[i], "...") %in% names(formals(fns[[i]]))),
    NA
  )
  can_be <- which(fits & takes)
  if (length(can_be) > 1) {
    cli::cli_abort(
      "{.code {column}} in the plan can be an argument of {.or {.fn {names(fns)[can_be]}}}. Give one of the functions another name.",
      call = called_function()
    )
  }
  if (length(can_be) == 0) {
    one <- which(fits)[1]
    if (roles[one] == "generate") {
      plan_check_arguments(names(fns)[one], fns[[one]], name[one])
    } else {
      analysis_check_arguments(names(fns)[one], fns[[one]], name[one])
    }
  }
  list(role = roles[can_be], fn = names(fns)[can_be], name = name[can_be])
}


## ---- drop_failed ------------------------------------------------------------

drop_failed_from <- function(plan) {
  drop_failed <- unique(plan$drop_failed) %||% FALSE
  # it holds for the whole study
  if (length(drop_failed) > 1) {
    cli::cli_abort(
      "{.code drop_failed} in the plan must be the same in every row.",
      call = called_function()
    )
  }
  check_drop_failed(drop_failed)
  drop_failed
}

check_drop_failed <- function(drop_failed) {
  if (!isTRUE(drop_failed) && !isFALSE(drop_failed)) {
    cli::cli_abort(
      "{.arg drop_failed} must be TRUE or FALSE.",
      call = called_function()
    )
  }
}
