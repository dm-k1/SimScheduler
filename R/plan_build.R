## =====================================================================
##  Makes the plan from what create_plan() or simulation() gets: a row per
##  setting, with the names of its functions, their arguments and its options
##
##    study, rfile          only when given: the name of the study, and the file
##                          with its functions
##    task                  a number: the rows of one create_task() have the same
##    generate              the name of the function
##    arg_<generate>_<name> an argument of that function
##    label_<name>          only for the results tables
##    analyse, arg_<analyse>_<name>, from_generate
##                          only when given: see analysis_create.R
##    methods               only when given: the name of the list
##    precision_measure     the name of the measure
##    target                its number
##    first_datasets, batch
##    max_failed_datasets   only when it is not the usual number everywhere
##    drop_failed           only when TRUE
##    summarise             only when given: the name of the function
##
##  The user writes short names, and gets short names in the results. Only the
##  plan has them in full, so no name is taken for the user's arguments
## =====================================================================

plan_options <- c(
  "study",
  "rfile",
  "task",
  "generate",
  "analyse",
  "from_generate",
  "methods",
  "precision_measure",
  "target",
  "first_datasets",
  "batch",
  "max_failed_datasets",
  "drop_failed",
  "summarise"
)

## `generate`: from task_function(). `analyse`: from analysis_given(). `once`:
## what holds for the whole study: see plan_add_once()
plan_build <- function(
  tasks,
  generate,
  analyse,
  precision_measure,
  first_datasets,
  batch,
  max_failed_datasets,
  drop_failed,
  once = list()
) {
  check_drop_failed(drop_failed)
  check_numbers(batch, "batch", whole = TRUE)
  check_one(batch, "batch")
  check_one(max_failed_datasets, "max_failed_datasets")
  check_max_failed(max_failed_datasets)
  if (!is.null(first_datasets)) {
    check_one(first_datasets, "first_datasets")
  }
  if (!is.null(precision_measure)) {
    measure_check(precision_measure)
  }
  rows <- task_rows(tasks)
  rows <- lapply(rows, with_generate, generate)

  generates <- vapply(rows, function(row) row$options$generate$name, "")
  short <- one_table(lapply(rows, `[[`, "values"))
  check_columns(short)
  plan <- data.frame(
    task = vapply(rows, `[[`, 1, "task"),
    generate = generates
  )
  plan <- cbind(plan, long_columns(short, rows, generates))
  plan <- analysis_columns(
    plan,
    lapply(rows, function(row) row$options$analyse %||% analyse)
  )
  measures <- lapply(rows, measure_of_row, precision_measure)
  plan$precision_measure <- vapply(measures, `[[`, "", "name")
  plan$target <- vapply(measures, `[[`, 1, "target")
  plan$first_datasets <- first_of_rows(rows, measures, first_datasets)
  plan$batch <- vapply(
    rows,
    function(row) as.double(row$options$batch %||% batch),
    1
  )
  most <- vapply(
    rows,
    function(row) {
      as.double(row$options$max_failed_datasets %||% max_failed_datasets)
    },
    1
  )
  if (any(most != usual_max_failed)) {
    plan$max_failed_datasets <- most
  }
  if (drop_failed) {
    plan$drop_failed <- TRUE
  }
  plan_check(plan_add_once(plan, once))
}

## With a column for each of these that is given, in the order of plan_options.
## `once`: list(study, rfile, methods, summarise), names as text
plan_add_once <- function(plan, once) {
  once <- Filter(Negate(is.null), once)
  plan_once(once)
  first <- once[intersect(c("study", "rfile"), names(once))]
  before <- names(plan)[cumsum(names(plan) == "precision_measure") == 0]
  after <- setdiff(names(plan), before)
  columns <- c(
    lapply(first, rep, nrow(plan)),
    as.list(plan[before]),
    lapply(once["methods" == names(once)], rep, nrow(plan)),
    as.list(plan[after]),
    lapply(once["summarise" == names(once)], rep, nrow(plan))
  )
  as.data.frame(columns, optional = TRUE)
}

plan_once <- function(once) {
  for (name in names(once)) {
    value <- once[[name]]
    is_text <- is.character(value) && length(value) == 1
    if (!is.null(value) && !(is_text && !value %in% c(NA, ""))) {
      cli::cli_abort(
        "{.arg {name}} must be one text.",
        call = called_function()
      )
    }
  }
}

## All combinations as a table: a row for each. The first value changes slowest.
## Without values one row without columns
plan_combinations <- function(values) {
  if (length(values) == 0) {
    return(data.frame(row.names = 1L))
  }
  check_plain_columns(values)
  empty <- names(values)[lengths(values) == 0]
  if (length(empty) > 0) {
    cli::cli_abort(
      "{.arg {empty[1]}} has no value.",
      call = called_function()
    )
  }
  plain_design(rev(expand.grid(
    rev(values),
    KEEP.OUT.ATTRS = FALSE,
    stringsAsFactors = FALSE
  )))
}

## A row with its `generate` function, which takes its arguments
with_generate <- function(row, generate) {
  row$options$generate <- row$options$generate %||% generate
  generate <- row$options$generate
  if (is.null(generate)) {
    cli::cli_abort(
      "{.arg generate} is missing: the function that makes one dataset.",
      call = called_function()
    )
  }
  if (!is.null(generate$fn)) {
    given <- names(row$values)[!startsWith(names(row$values), "label_")]
    plan_check_arguments(generate$name, generate$fn, given)
  }
  row
}

## Rows with other columns in one table, with NA where a row has none
one_table <- function(rows) {
  if (length(unlist(rows, recursive = FALSE)) == 0) {
    return(data.frame(row.names = seq_along(rows)))
  }
  rows <- lapply(rows, function(row) as.list(plain_design(row)))
  rows <- lapply(rows, unname_empty)
  names <- unique(unlist(lapply(rows, names)))
  columns <- lapply(stats::setNames(names, names), function(name) {
    values <- lapply(rows, function(row) row[[name]] %||% NA)
    plan_check_kind(values, name)
    unlist(values)
  })
  as.data.frame(columns, optional = TRUE)
}

unname_empty <- function(row) if (length(row) == 0) list() else row

## The results have one column for it
plan_check_kind <- function(values, name) {
  kinds <- unique(unlist(lapply(values, function(value) {
    if (!all(is.na(value))) typeof(value)
  })))
  if (length(kinds) > 1) {
    cli::cli_abort(
      c(
        "{.arg {name}} is text in one setting and a number, or {.val {TRUE}} or {.val {FALSE}}, in another.",
        i = "Both would be in one column of the results. Give one of them another name."
      ),
      call = called_function()
    )
  }
}

## The arguments with their names in full, each `generate` function its own
## columns. Labels stay as they are
long_columns <- function(short, rows, generates) {
  columns <- list()
  for (name in names(short)) {
    if (startsWith(name, "label_")) {
      columns <- c(columns, short[name])
      next
    }
    has <- vapply(rows, function(row) name %in% names(row$values), NA)
    for (generate in unique(generates[has])) {
      column <- short[[name]]
      column[generates != generate] <- NA
      long <- paste0("arg_", generate, "_", name)
      if (long %in% names(columns)) {
        cli::cli_abort(
          "Two arguments would have the same column {.code {long}} in the plan. Give one of the functions another name.",
          call = called_function()
        )
      }
      columns[[long]] <- column
    }
  }
  if (length(columns) == 0) {
    return(data.frame(row.names = seq_along(rows)))
  }
  as.data.frame(columns, optional = TRUE)
}

## The measure of a row, with its own number if it has one
measure_of_row <- function(row, general) {
  measure <- row$options$precision_measure %||% general
  if (is.null(measure)) {
    cli::cli_abort(
      c(
        "{.arg precision_measure} is missing: it says when there are enough datasets.",
        i = "Such as {.code measure_mcse(0.02)}, until the mean is that precise, or {.code measure_count(500)}, a fixed number."
      ),
      call = called_function()
    )
  }
  measure$name <- measure$name %||% measure_unnamed
  measure$target <- as.double(row$options$target %||% measure$target)
  measure
}

## For one that is made in the call itself: create_measure(...)(0.1)
measure_unnamed <- "precision_measure"

## A general number is for the settings that are measured, unless there are none
first_of_rows <- function(rows, measures, general) {
  counted <- vapply(measures, function(one) one$name == "measure_count", NA)
  vapply(
    seq_along(rows),
    function(i) {
      own <- rows[[i]]$options$first_datasets
      if (counted[i]) {
        as.double(own %||% (if (all(counted)) general) %||% 0)
      } else {
        as.double(own %||% general %||% 100)
      }
    },
    1
  )
}

check_one <- function(x, name) {
  if (length(x) != 1) {
    cli::cli_abort(
      c(
        "{.arg {name}} must be one number.",
        i = "For another one per task, use {.arg .{name}} in {.fn create_task}."
      ),
      call = called_function()
    )
  }
}
