## =====================================================================
##  A study's file (R): finding it, reading it, and what a task gets from it
## =====================================================================

## A study by its name, such as "1b_invariance", or by its file
study_file_of <- function(study) {
  if (!is.character(study) || length(study) != 1 || is.na(study)) {
    cli::cli_abort(
      "A study is given by its name or its file, as text.",
      call = called_function()
    )
  }
  if (file.exists(study) && !dir.exists(study)) {
    return(check_study_file(study))
  }
  files <- Sys.glob(file.path(c(".", "*"), "studies", paste0(study, ".R")))
  if (length(files) != 1) {
    cli::cli_abort(
      "{length(files)} studies are called {.val {study}}; give the file.",
      call = called_function()
    )
  }
  files
}

## All that is saved comes next to the folder studies/, so the file must be in
## one. From inside that folder its path does not show it: then it gets its
## whole path
check_study_file <- function(file) {
  in_studies <- function(file) basename(dirname(file)) == "studies"
  if (!in_studies(file) && !grepl("^([/~\\\\]|[A-Za-z]:)", file)) {
    file <- gsub("/([.]/)+", "/", file.path(getwd(), file))
  }
  if (!in_studies(file) || !endsWith(file, ".R")) {
    cli::cli_abort(
      c(
        "A study must be in a folder {.file studies}, as {.file studies/<study>.R}, not {.file {file}}.",
        i = "What is saved comes next to that folder."
      ),
      call = called_function()
    )
  }
  file
}

study_name <- function(study_file) sub("[.]R$", "", basename(study_file))

project_of <- function(study_file) dirname(dirname(study_file))

## What one task runs: list(generate, analyse, assigned, method, settings), the
## last two only with `methods`. `assigned`: what `analyse` gets next to the
## data. `settings`: the arguments of the method itself. A method in the list is
## a function of its own, so a change in one says nothing about the others
functions_of <- function(row, simulation) {
  with_method <- !is.na(row$methods)
  settings <- paste0("arg_", names(simulation$settings), recycle0 = TRUE)
  list(
    generate = simulation$generate[[row$generate]],
    analyse = simulation$analyse[[row$analyse]],
    assigned = analysis_assigned(row),
    method = if (with_method) simulation$methods[[row$arg_method]],
    settings = if (with_method) arguments_of(row[settings], 1)
  )
}

## The arguments a function has, of those that are there
arguments_for <- function(fn, arguments) {
  takes <- names(formals(fn))
  if ("..." %in% takes) {
    takes <- c(takes, setdiff(names(arguments), "dataset"))
  }
  arguments[names(arguments) %in% takes]
}

## The plan with a row per method, that `analyse` gets as `method`, and its
## settings, which are arguments of that task only. `setting` stays
## that of the plan's row; `id` is unique
with_methods <- function(plan, simulation) {
  if (is.null(simulation$methods)) {
    plan$id <- plan$setting
    return(plan)
  }
  methods <- names(simulation$methods)
  rows <- rep(seq_len(nrow(plan)), each = length(methods))
  each <- plan[rows, , drop = FALSE]
  each$arg_method <- rep(methods, nrow(plan))
  each$id <- file.path(each$setting, as_file_name(each$arg_method))
  for (name in names(simulation$settings)) {
    each[[paste0("arg_", name)]] <- rep(
      simulation$settings[[name]],
      nrow(plan)
    )
  }
  rownames(each) <- NULL
  each
}

## Before anything runs: do the functions take what the plan gives them? `row`:
## of the plan with a row per method
check_task_arguments <- function(fns, row) {
  task <- row$setting
  given <- setdiff(names(arguments_of(row, 1)), of_the_method(fns))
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
  if (!is.null(fns$method) && !any(c("method", "...") %in% takes$analyse)) {
    cli::cli_abort(
      "{task}: the function in {.code analyse} needs an argument {.arg method}, because there are {.arg methods}.",
      call = called_function()
    )
  }
  check_settings_not_taken(takes, names(fns$settings), task)
  if (!"data" %in% takes$analyse) {
    cli::cli_abort(
      "{task}: the function in {.code analyse} needs an argument {.arg data}.",
      call = called_function()
    )
  }
  plan_check_arguments(row$generate, fns$generate, given)
  lacking <- lacking_values(fns$generate, given)
  if (length(lacking) > 0) {
    cli::cli_abort(
      "{task}: there is no value for the argument {.arg {lacking}}.",
      call = called_function()
    )
  }
  check_not_shortened(fns$generate, given, task)
  from <- from_of_text(row$from_generate)
  analysis_check(fns, from, given, task, row[what_runs])
}

## Only the method gets its settings. An argument with that name would silently
## keep its default
check_settings_not_taken <- function(takes, settings, task) {
  for (part in names(takes)) {
    both <- intersect(takes[[part]], settings)
    if (length(both) > 0) {
      cli::cli_abort(
        c(
          "{task}: the function in {.code {part}} has an argument {.arg {both[1]}}, but that is also one of a method.",
          i = "Only the method gets it. Give one of them another name."
        ),
        call = called_function()
      )
    }
  }
}

## The arguments without a default that get no value from `given`
lacking_values <- function(fn, given) {
  no_default <- vapply(
    formals(fn),
    function(x) is.name(x) && !nzchar(as.character(x)),
    NA
  )
  setdiff(names(formals(fn))[no_default], c(given, "dataset", "..."))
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
          "{task}: R would use the argument {.arg {name}} as {.arg {longer[1]}}, because the function has {.arg ...}.",
          i = "Give one of them another name."
        ),
        call = called_function()
      )
    }
  }
}

## Reads a study's file: its simulation(), with `functions`, the environment
## that the file ran in. The functions find the master seed there as
## `master_seed`.
load_study <- function(study_file, seed = 0) {
  functions <- new.env(parent = globalenv())
  functions$master_seed <- as.integer(seed)
  small <- read_small_run(study_file)
  before <- as.list(being_loaded)
  on.exit({
    being_loaded$found <- before$found
    being_loaded$plan <- before$plan
  })
  being_loaded$found <- list()
  # a small copy has no plan of its own
  being_loaded$plan <- file.path(
    small$project %||% project_of(study_file),
    "plan",
    paste0(study_name(study_file), ".csv")
  )
  tryCatch(
    sys.source(study_file, functions, keep.source = FALSE),
    error = function(e) {
      cli::cli_abort(
        "The study {study_name(study_file)} cannot be read.",
        parent = e,
        call = called_function()
      )
    }
  )
  found <- being_loaded$found
  if (length(found) != 1) {
    cli::cli_abort(
      "{.file {study_file}} must have one {.fn simulation}, not {length(found)}.",
      call = called_function()
    )
  }
  simulation <- found[[1]]
  if (!is.null(small)) {
    simulation <- small_simulation(simulation, small, functions)
  }
  simulation$functions <- functions
  simulation
}
