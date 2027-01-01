## =====================================================================
##  The plan: what a simulation() asks, as a table with a row per task. The
##  engine works with it. A task's name and its folder follow from the row, and
##  so do its seeds, so what is made here must stay the same for saved work
##
##    generate, analyse            the names of the functions
##    arg_<name>                   the arguments
##    methods                      "methods" when there are any, otherwise NA
##    stop_rule                    the name of the function that measures, or
##                                 "count"
##    target, first, batch         see simulation()
##    label_<name>                 only for the results tables
##    task                         the name of the task
## =====================================================================

make_plan <- function(simulation) {
  design <- plain_design(simulation$design)
  label <- startsWith(names(design), "label_")
  arguments <- design[!label]
  names(arguments) <- paste0("arg_", names(arguments), recycle0 = TRUE)
  stopping <- simulation$stopping
  # a data frame without columns would lose its rows
  plan <- data.frame(generate = rep(simulation$names$generate, nrow(design)))
  plan$analyse <- simulation$names$analyse
  plan[names(arguments)] <- arguments
  plan$methods <- if (is.null(simulation$methods)) NA else "methods"
  plan$stop_rule <- stopping$name
  plan$target <- stopping$target
  plan$first <- stopping$first
  plan$batch <- stopping$batch
  plan[names(design)[label]] <- design[label]
  plan$task <- vapply(seq_len(nrow(plan)), function(i) task_name(plan, i), "")
  plan
}

## The values as the engine compares them: numbers as doubles, and text
plain_design <- function(design) {
  design <- as.data.frame(design) # also a grouped one, or a data.table
  design[] <- lapply(design, function(column) {
    if (is.numeric(column)) {
      as.double(column)
    } else if (is.factor(column)) {
      as.character(column)
    } else {
      column
    }
  })
  rownames(design) <- NULL
  design
}

## The columns of the functions
what_runs <- c("generate", "analyse")

## The columns on how much to run. All others are the functions, their
## arguments and the labels
how_much <- c("methods", "stop_rule", "target", "first", "batch")

## All that can be seen without running anything
check_simulation <- function(simulation) {
  wrong <- function(text) {
    cli::cli_abort(text, call = called_function(), .envir = parent.frame())
  }
  for (name in c("generate", "analyse")) {
    if (!is.function(simulation[[name]])) {
      wrong("{.arg {name}} must be a function, and not its name as text.")
    }
  }
  if (is.null(simulation$names$generate)) {
    wrong(c(
      "{.arg generate} must be a function with a name.",
      i = "The seeds are made from that name: {.code make_data <- function(...)}, and then {.code generate = make_data}."
    ))
  }
  if (!is.null(simulation$summarise) && !is.function(simulation$summarise)) {
    wrong("{.arg summarise} must be a function.")
  }
  check_drop_failed(simulation$drop_failed)
  check_design(simulation$design, "design", simulation)
  numbers <- simulation$stopping[c("target", "first", "batch")]
  fixed <- is.null(simulation$stopping$measure)
  names(numbers) <- c(
    if (fixed) "datasets_needed" else "target",
    "first_datasets",
    "batch"
  )
  check_one_or_each(numbers, nrow(simulation$design))
  check_smoke(
    simulation$smoke,
    simulation$design,
    names(simulation$methods) %||% character()
  )
}

## `numbers`: a list with the names of the arguments
check_one_or_each <- function(numbers, rows) {
  for (name in names(numbers)) {
    given <- length(numbers[[name]])
    if (!given %in% c(1, rows)) {
      cli::cli_abort(
        "{.arg {name}} has {given} values, but the design has {rows} row{?s}: give one, or one per row.",
        call = called_function()
      )
    }
  }
}

## What can be seen of a design, or a plan, without the functions. `name`: that
## of the argument
check_columns <- function(design, name) {
  wrong <- function(text) {
    text[1] <- paste0("{.arg {name}}: ", text[1])
    cli::cli_abort(
      text,
      call = called_function(),
      .envir = parent.frame()
    )
  }
  if (!is.data.frame(design) || nrow(design) == 0) {
    wrong("must be a data frame with one or more rows.")
  }
  check_plain_columns(design)
  for (column in names(design)) {
    almost <- almost_whole(design[[column]])
    if (length(almost) > 0) {
      # nolint next: object_usage_linter. In the message.
      number <- format(almost[1], digits = 17)
      wrong(c(
        "{.code {column}} has {number}, which is almost {round(almost[1])}. Then a function such as {.fn rnorm} can take a number less.",
        i = "It comes from a calculation: put {.fn round} around it."
      ))
    }
  }
  empty <- vapply(design, function(column) any(column %in% ""), NA)
  if (any(empty)) {
    wrong(
      "{.code {names(design)[empty][1]}} has an empty text. Use {.code NA} for an argument that is not passed."
    )
  }
}

## Also the functions must take its columns
check_design <- function(design, name, simulation) {
  wrong <- function(text) {
    text[1] <- paste0("{.arg {name}}: ", text[1])
    cli::cli_abort(
      text,
      call = called_function(),
      .envir = parent.frame()
    )
  }
  check_columns(design, name)
  short <- sub("^label_", "", names(design))
  taken <- c(
    "task",
    "dataset",
    "master_seed",
    "error",
    "data",
    if (!is.null(simulation$methods)) "method"
  )
  twice <- short[duplicated(short)]
  if (length(twice) > 0) {
    wrong("two columns would be called {.code {twice[1]}} in the results.")
  }
  if (any(short %in% taken)) {
    wrong(
      "a column cannot be called {.code {short[short %in% taken][1]}}: SimScheduler uses that name itself."
    )
  }
  both <- intersect(names(simulation$settings), c(short, taken))
  if (length(both) > 0) {
    wrong(
      "a setting of a method cannot be called {.code {both[1]}}: the results have a column with that name already."
    )
  }
  simulation$design <- design
  # with one number, as those of the stopping rule are for the rows of `design`
  simulation$stopping[c("target", "first", "batch")] <- 1
  plan <- make_plan(simulation)
  same <- duplicated(tolower(plan$task))
  if (any(same)) {
    wrong("two rows have the same arguments: {plan$task[same]}.")
  }
  each <- with_methods(plan, simulation)
  for (i in seq_len(nrow(each))) {
    fns <- functions_of(each[i, ], simulation)
    check_task_arguments(fns, names(arguments_of(each, i)), each$task[i])
  }
}

## The numbers that a calculation was meant to give as whole, such as 0.29 *
## 100, which is 28.999999999999996. Not those near 0
almost_whole <- function(x) {
  if (!is.numeric(x)) {
    return(numeric())
  }
  x <- x[is.finite(x)]
  off <- abs(x - round(x))
  x[off > 0 & off < pmin(1e-6, 1e-12 * abs(x)) & round(x) != 0]
}

## What the function of a row gets. Without the blank cells, so a new column for
## other rows leaves this one as it was
arguments_of <- function(plan, i) {
  columns <- grep("^arg_", names(plan), value = TRUE)
  arguments <- as.list(plan[i, columns, drop = FALSE])
  names(arguments) <- sub("^arg_", "", columns)
  without_na(arguments)
}

without_na <- function(arguments) Filter(Negate(is.na), as.list(arguments))

## sample_of_skewed_n10: text as it is, numbers after their argument's name
task_name <- function(plan, i) {
  parts <- name_parts(arguments_of(plan, i))
  as_file_name(paste(c(plan$generate[i], parts), collapse = "_"))
}

name_parts <- function(arguments) {
  Map(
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
}

as_file_name <- function(name) gsub("[^A-Za-z0-9._-]+", "-", name)

## The columns of the results that the analysis may not return: SimScheduler
## adds them, or the design has a value for them, which would be replaced
taken_columns <- function(row) {
  from_plan <- for_results(row)
  filled <- !vapply(from_plan, is.na, NA)
  c(
    "task",
    "dataset",
    "master_seed",
    "error",
    names(from_plan)[filled]
  )
}

check_not_taken <- function(columns, taken) {
  twice <- intersect(columns, taken)
  if (length(twice) > 0) {
    cli::cli_abort(
      "The results have a column {.code {twice[1]}}, but that comes from the design or SimScheduler itself. Give it another name.",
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
