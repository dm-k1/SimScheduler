## =====================================================================
##  Reading a study's two files: the plan (CSV) and its functions (R), with a check of
##  both
## =====================================================================

## ---- The plan ----------------------------------------------------------------------------

## The files to run; a plan that is a data frame becomes one first
plan_files_of <- function(plans, study) {
  if (!any(vapply(plans, is.data.frame, NA))) {
    if (length(plans) == 0) {
      stop("Give at least one plan", call. = FALSE)
    }
    return(vapply(unlist(plans), plan_file_of, "", USE.NAMES = FALSE))
  }
  if (length(plans) > 1 || is.null(study) || !file.exists(study)) {
    stop("A plan that is a data frame runs alone, with its R file in `study`", call. = FALSE)
  }
  name <- sub("[.]R$", ".csv", basename(study))
  write_plan(plans[[1]], file.path(dirname(dirname(study)), "plan", name))
}

## A study by its name, such as "1b_invariance", or by its plan file
plan_file_of <- function(study) {
  if (file.exists(study) && !dir.exists(study)) {
    return(study)
  }
  files <- Sys.glob(file.path(c(".", "*"), "plan", paste0(study, ".csv")))
  if (length(files) != 1) {
    stop(length(files), " plans are called ", study, "; give the plan file", call. = FALSE)
  }
  files
}

## A plan as a table, with the columns that may be left out. Text stays text (a column of
## only "true" too), numbers are doubles, and TRUE and FALSE are logical
read_plan <- function(file) {
  plan <- read_columns(file)
  check_plan(plan, file)
  plan[setdiff(how_much, names(plan))] <- NA
  plan$task <- vapply(seq_len(nrow(plan)), function(i) task_name(plan, i), "")
  same <- duplicated(tolower(plan$task))
  if (any(same)) {
    stop(file, ": two rows have the same arguments: ", toString(plan$task[same]))
  }
  # a task on its own is a group with the task's name
  both <- is.na(plan$measured_together) & plan$task %in% plan$measured_together
  if (any(both)) {
    stop(file, ": `measured_together` has the name of another task: ", toString(plan$task[both]))
  }
  plan
}

read_columns <- function(file) {
  plan <- utils::read.csv(
    file,
    colClasses = "character",
    na.strings = "",
    strip.white = TRUE,
    check.names = FALSE
  )
  # Excel puts an invisible mark at the start of the file
  first_name <- charToRaw(names(plan)[1])
  if (identical(utils::head(first_name, 3), as.raw(c(0xef, 0xbb, 0xbf)))) {
    names(plan)[1] <- rawToChar(first_name[-(1:3)])
  }
  plan[] <- lapply(plan, function(column) {
    # NA alone fits with text and with numbers
    if (all(is.na(column))) {
      return(NA)
    }
    if (all(column %in% c("TRUE", "FALSE", NA))) {
      return(as.logical(column))
    }
    number <- suppressWarnings(as.numeric(column))
    if (any(is.na(number) & !is.na(column))) column else number
  })
  plan
}

## The functions that make the data and analyse them
what_runs <- c("generate", "analyse")

## The columns on how much to run. All others are the function, its arguments and labels
how_much <- c(
  "methods",
  "target_type",
  "target",
  "first",
  "batch",
  "measured_together"
)

check_plan <- function(plan, file) {
  wrong <- function(...) stop(file, ": ", ..., call. = FALSE)
  lacking <- setdiff(c(what_runs, "target_type", "target", "batch"), names(plan))
  if (length(lacking) > 0) {
    wrong("has no column ", toString(lacking))
  }
  known <- names(plan) %in% c(what_runs, how_much) | grepl("^(arg|label)_.", names(plan))
  if (!all(known)) {
    wrong(
      "the names of other columns must begin with arg_ or label_: ",
      toString(names(plan)[!known])
    )
  }
  short <- names(for_results(plan))
  taken <- short[
    duplicated(short) | short %in% c("task", "dataset", "master_seed", "data", how_much)
  ]
  if (length(taken) > 0) {
    wrong("two columns would be called `", taken[1], "` in the results")
  }
  if ("methods" %in% names(plan) && "method" %in% short) {
    wrong("`methods` makes a column `method` in the results, so no other column can be that")
  }
  if (nrow(plan) == 0) {
    wrong("has no rows")
  }
  needed <- c(what_runs, "target_type", "target")
  if (anyNA(plan[needed])) {
    wrong("one of ", toString(needed), " is blank in some rows")
  }
  if (!is.numeric(plan$target) || any(plan$target <= 0)) {
    wrong("`target` must be a number above 0")
  }
  plan[setdiff(how_much, names(plan))] <- NA
  whole <- function(x) is.numeric(x) & !is.na(x) & x >= 1 & x %% 1 == 0
  count <- plan$target_type == "count"
  if (
    !all(whole(plan$batch)) || !all(whole(plan$first[!count])) || !all(whole(plan$target[count]))
  ) {
    wrong("`first`, `batch` and a count's `target` must be whole numbers, 1 or more")
  }
  if (any(plan$first[plan$target_type == "mcse"] < 2)) {
    wrong("`first` must be 2 or more for an mcse: one dataset has no spread")
  }
  if (!all(is.na(plan$first[count]))) {
    wrong("`first` must be blank for a count")
  }
  how <- unique(plan[c("measured_together", "target_type", "target")])
  if (anyDuplicated(how$measured_together[!is.na(how$measured_together)])) {
    wrong("tasks measured together need the same `target_type` and `target`")
  }
}

## What the function of a row gets. Without the blank cells, so a new column for other rows
## leaves this one as it was
arguments_of <- function(plan, i) {
  columns <- grep("^arg_", names(plan), value = TRUE)
  arguments <- as.list(plan[i, columns, drop = FALSE])
  names(arguments) <- sub("^arg_", "", columns)
  Filter(Negate(is.na), arguments)
}

## sample_of_skewed_n10: text as it is, numbers after their argument's name
task_name <- function(plan, i) {
  arguments <- arguments_of(plan, i)
  parts <- Map(
    function(name, value) {
      if (is.character(value)) {
        value
      } else {
        paste0(name, format(value, digits = 15, scientific = FALSE))
      }
    },
    names(arguments),
    arguments
  )
  as_file_name(paste(c(plan$generate[i], parts), collapse = "_"))
}

as_file_name <- function(name) gsub("[^A-Za-z0-9._-]+", "-", name)

## A row as it is in the results: the function, its arguments and the labels, without the
## beginnings of their names
for_results <- function(row) {
  row <- row[setdiff(names(row), c(what_runs, how_much, "task", "id"))]
  names(row) <- sub("^(arg|label)_", "", names(row))
  row
}


## ---- The study's functions ---------------------------------------------------------------

## What one task runs: list(generate, analyse, method), `method` only with `methods`. A method in
## the list is a function of its own, so a change in one says nothing about the others.
functions_of <- function(row, functions) {
  list(
    generate = functions[[row$generate]],
    analyse = functions[[row$analyse]],
    method = if (!is.na(row$methods)) functions[[row$methods]][[row$arg_method]]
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
    if (!are_functions || length(methods) == 0 || !all(nzchar(names(methods) %||% ""))) {
      stop("The study needs `", row$methods, "`, a list of functions with names", call. = FALSE)
    }
    methods <- names(methods)
    row <- row[rep(1, length(methods)), ]
    row$arg_method <- methods
    row$id <- file.path(row$task, as_file_name(methods))
    if (anyDuplicated(tolower(row$id))) {
      stop("Two methods in `", row$methods[1], "` have the same name", call. = FALSE)
    }
    row
  })
  dplyr::bind_rows(rows)
}

## Before anything runs: do the functions take what the plan gives them?
check_task_arguments <- function(fns, given, task) {
  takes <- list(generate = names(formals(fns$generate)), analyse = names(formals(fns$analyse)))
  if ("method" %in% takes$generate && !is.null(fns$method)) {
    stop(task, ": the function in `generate` must not depend on `method`", call. = FALSE)
  }
  if (!"data" %in% takes$analyse) {
    stop(task, ": the function in `analyse` needs an argument data", call. = FALSE)
  }
  both <- unlist(takes)
  extra <- if (!"..." %in% both) setdiff(given, both)
  if (length(extra) > 0) {
    stop(task, ": neither function has an argument ", toString(extra), call. = FALSE)
  }
  check_arguments(fns$generate, intersect(given, takes$generate), task)
  check_arguments(fns$analyse, c("data", intersect(given, takes$analyse)), task)
}

check_arguments <- function(fn, given, task) {
  takes <- names(formals(fn))
  extra <- if (!"..." %in% takes) setdiff(given, takes)
  no_default <- vapply(formals(fn), function(x) is.name(x) && !nzchar(as.character(x)), NA)
  lacking <- setdiff(takes[no_default], c(given, "dataset", "..."))
  if (length(extra) > 0) {
    stop(task, ": the function has no argument ", toString(extra), call. = FALSE)
  }
  if (length(lacking) > 0) {
    stop(task, ": the plan has no value for the argument ", toString(lacking), call. = FALSE)
  }
}

## A study's functions, in an environment of their own. They find the master seed
## there as `master_seed`.
load_study <- function(plan_file, seed = 0) {
  file <- file.path(dirname(dirname(plan_file)), "studies", sub("csv$", "R", basename(plan_file)))
  functions <- new.env(parent = globalenv())
  functions$master_seed <- as.integer(seed)
  sys.source(file, functions, keep.source = FALSE)
  plan <- read_plan(plan_file)
  own_targets <- setdiff(plan$target_type, c("count", "mcse"))
  own <- unique(c(plan$generate, plan$analyse, own_targets))
  for (name in own) {
    if (!is.function(functions[[name]])) {
      stop(file, " needs a function ", name, "(), for ", plan_file, call. = FALSE)
    }
  }
  # a study's own mcse() comes before the one of this package
  if ("mcse" %in% plan$target_type && is.function(functions$mcse)) {
    own_targets <- c(own_targets, "mcse")
  }
  for (name in own_targets) {
    if (length(formals(functions[[name]])) != 2) {
      stop(
        file,
        ": ",
        name,
        "() must take (results, target), because the plan has `target_type` ",
        name,
        if (name == "mcse") ". For the usual MCSE, give your function another name",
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
