## =====================================================================
##  The plan (CSV): finding, reading and checking it, and what a row says
## =====================================================================

## A study by its name, such as "1b_invariance", or by its plan file
plan_file_of <- function(study) {
  if (file.exists(study) && !dir.exists(study)) {
    return(study)
  }
  files <- Sys.glob(file.path(c(".", "*"), "plan", paste0(study, ".csv")))
  if (length(files) != 1) {
    cli::cli_abort(
      "{length(files)} plans are called {.val {study}}; give the plan file.",
      call = called_function()
    )
  }
  files
}

## A plan as a table, with the columns that may be left out. Text stays text (a
## column of only "true" too), numbers are doubles, and TRUE and FALSE are
## logical
read_plan <- function(file) {
  plan <- read_columns(file)
  check_plan(plan, file)
  plan[setdiff(how_much, names(plan))] <- NA
  plan$task <- vapply(seq_len(nrow(plan)), function(i) task_name(plan, i), "")
  same <- duplicated(tolower(plan$task))
  if (any(same)) {
    cli::cli_abort(
      "{.file {file}}: two rows have the same arguments: {plan$task[same]}.",
      call = called_function()
    )
  }
  # a task on its own is a group with the task's name
  both <- is.na(plan$measured_together) & plan$task %in% plan$measured_together
  if (any(both)) {
    cli::cli_abort(
      "{.file {file}}: {.code measured_together} has the name of another task: {plan$task[both]}.",
      call = called_function()
    )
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

## The columns on how much to run. All others are the function, its arguments
## and labels
how_much <- c(
  "methods",
  "target_type",
  "target",
  "first",
  "batch",
  "measured_together"
)

check_plan <- function(plan, file) {
  # `text` can use what is known here, in { }
  wrong <- function(text) {
    cli::cli_abort(
      paste("{.file {file}}:", text),
      call = called_function(),
      .envir = parent.frame()
    )
  }
  twice <- names(plan)[duplicated(names(plan))]
  if (length(twice) > 0) {
    wrong("has two columns {.code {twice[1]}}.")
  }
  lacking <- setdiff(
    c(what_runs, "target_type", "target", "batch"),
    names(plan)
  )
  if (length(lacking) > 0) {
    wrong("has no column {.code {lacking}}.")
  }
  known <- names(plan) %in%
    c(what_runs, how_much) |
    grepl("^(arg|label)_.", names(plan))
  if (!all(known)) {
    wrong(
      "the names of other columns must begin with arg_ or label_: {.code {names(plan)[!known]}}."
    )
  }
  short <- names(for_results(plan))
  taken <- short[
    duplicated(short) |
      short %in% c("task", "dataset", "master_seed", "data", how_much)
  ]
  if (length(taken) > 0) {
    wrong("two columns would be called {.code {taken[1]}} in the results.")
  }
  if ("methods" %in% names(plan) && "method" %in% short) {
    wrong(
      "{.code methods} makes a column {.code method} in the results, so no other column can be that."
    )
  }
  if (nrow(plan) == 0) {
    wrong("has no rows.")
  }
  needed <- c(what_runs, "target_type", "target")
  if (anyNA(plan[needed])) {
    wrong("one of {.code {needed}} is blank in some rows.")
  }
  if (!is.numeric(plan$target) || any(plan$target <= 0)) {
    wrong("{.code target} must be a number above 0.")
  }
  plan[setdiff(how_much, names(plan))] <- NA
  whole <- function(x) is.numeric(x) & !is.na(x) & x >= 1 & x %% 1 == 0
  count <- plan$target_type == "count"
  if (
    !all(whole(plan$batch)) ||
      !all(whole(plan$first[!count])) ||
      !all(whole(plan$target[count]))
  ) {
    wrong(
      "{.code first}, {.code batch} and a count's {.code target} must be whole numbers, 1 or more."
    )
  }
  if (any(plan$first[plan$target_type == "mcse"] < 2)) {
    wrong(
      "{.code first} must be 2 or more for an mcse: one dataset has no spread."
    )
  }
  if (!all(is.na(plan$first[count]))) {
    wrong("{.code first} must be blank for a count.")
  }
  how <- unique(plan[c("measured_together", "target_type", "target")])
  if (anyDuplicated(how$measured_together[!is.na(how$measured_together)])) {
    wrong(
      "tasks measured together need the same {.code target_type} and {.code target}."
    )
  }
}

## What the function of a row gets. Without the blank cells, so a new column for
## other rows leaves this one as it was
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

## The columns of the results that the analysis may not return: SimScheduler
## adds them, or the plan has a value for them, which would be replaced
taken_columns <- function(row) {
  from_plan <- for_results(row)
  filled <- !vapply(from_plan, is.na, NA)
  c(
    "task",
    "dataset",
    "master_seed",
    "measured_together",
    names(from_plan)[filled]
  )
}

check_not_taken <- function(columns, taken) {
  twice <- intersect(columns, taken)
  if (length(twice) > 0) {
    cli::cli_abort(
      "The results have a column {.code {twice[1]}}, but that comes from the plan or SimScheduler itself. Give it another name.",
      call = called_function()
    )
  }
}

## A row as it is in the results: the function, its arguments and the labels,
## without the beginnings of their names
for_results <- function(row) {
  row <- row[setdiff(names(row), c(what_runs, how_much, "task", "id"))]
  names(row) <- sub("^(arg|label)_", "", names(row))
  row
}
