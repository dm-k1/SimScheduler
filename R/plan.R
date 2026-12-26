#' Plans and studies
#'
#' A study is two files with the same name in one project folder: a plan
#' (`plan/<study>.csv`) that says what to run and until when, and an R file
#' (`studies/<study>.R`) with its functions. [example_study()] makes a small
#' one to look at and change.
#'
#' @section The plan:
#' Make it with [create_plan()], or write the CSV yourself. A row is one
#' condition: a new row for every kind of dataset. Methods that are compared on
#' the same datasets do not need rows of their own: `analyse()` runs them all.
#'
#' Every plan has these columns in this order, blank where
#' not used. The columns of the condition, such as the sample size, go between
#' `generate` and `precision_measure`, and are free.
#'
#' | Column | Meaning |
#' | --- | --- |
#' | `generate` | The study's function that makes one dataset |
#' | `precision_measure` | The study's function that measures how precise the results are now, such as `mcse`. `none`: exactly `first` datasets, nothing is measured |
#' | `precision_target` | How precise is enough: the measure must be at most this |
#' | `sample_size_rule` | The function that says how many datasets would reach the target, such as `square_root`. Blank where nothing is measured |
#' | `first` | Datasets before the first measurement |
#' | `batch` | Datasets per batch: what one worker does at a time |
#' | `measured_together` | Tasks with the same text here are measured as one group |
#'
#' The columns before `precision_measure` are the condition. The others only say
#' how much to run, so a change there leaves saved results valid.
#'
#' @section The study:
#' Its functions, in the order they are used:
#'
#' * the one named in `generate`, called with `(condition, dataset)`: makes one
#'   dataset. `condition` is a list with those columns of the row, without
#'   the blank ones, and `dataset` the number of the dataset.
#' * `analyse(condition, data, dataset)`: a data frame with the results.
#' * the one named in `precision_measure`, called with `(results)`: a number per
#'   quantity, smaller when more precise, such as a Monte Carlo standard error.
#'   For a target that depends on the results: a data frame with columns
#'   `precision` and `target`.
#' * `summarise_study(results)`: the results tables, for [summarise_plan()].
#'
#' `results` has the rows of all datasets so far, with `dataset`, `task` and
#' the columns of the plan.
#'
#' The names follow the package SimDesign, where a study also is a table of
#' conditions and the steps generate, analyse and summarise. Two things differ:
#' `generate` is a column of the plan, so one study can make its data in
#' several ways, and `summarise_study()` gets the results of the whole study,
#' not of one condition.
#'
#' @section When is it enough?:
#' When the batches of a group are back, two functions named in the plan are
#' asked in turn:
#'
#' 1. `precision_measure`: how precise are the results now? The group is done
#'    when every quantity is at most its target.
#' 2. `sample_size_rule`: if not, how many datasets would reach the target? It
#'    is called with `(precision, target, datasets)` for the quantity furthest
#'    from its target, and its answer is rounded up to whole batches.
#'
#' The package has one rule, `square_root`: `datasets * (precision / target)^2`.
#' An MCSE is the SD divided by the square root of the number of datasets, so
#' half the MCSE takes four times the datasets. The SD is only an estimate, so
#' the group is measured again when the new batches are back. For another rule,
#' write a function in the study's file and name it in the plan.
#'
#' Stopping on the precision you measured has a small price: results that look
#' precise by chance stop earlier. Take `first` large enough for a fair
#' estimate of the SD.
#'
#' @section Seeds:
#' Every dataset has one seed, made from the master seed of [run_plans()], the
#' study, the task and the dataset's number. R's generator starts there before
#' `generate`, so everything random in the dataset follows from it, in
#' `analyse()` too. So the batch size, the order and the number
#' of workers do not change the results, and any dataset can be made again with
#' [run_one()]. A program outside R, such as Stan, needs a seed of its own: draw it
#' in `analyse()`, as in `seed <- sample.int(1e9, 1)`. The functions can also use
#' `master_seed`.
#'
#' @name plans
#' @family running
NULL

## A plan as a table. Text stays text (a column of only "true" too) and numbers
## are doubles, because a study may make its seeds from these values.
read_plan <- function(file) {
  plan <- read_columns(file)
  check_plan(plan, file)
  plan$task <- vapply(seq_len(nrow(plan)), function(i) task_name(condition_of(plan, i)), "")
  same <- duplicated(tolower(plan$task))
  if (any(same)) {
    stop(file, ": two rows have the same condition: ", toString(plan$task[same]))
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
  plan[] <- lapply(plan, function(column) {
    # NA alone fits with text and with numbers
    if (all(is.na(column))) {
      return(NA)
    }
    number <- suppressWarnings(as.numeric(column))
    if (any(is.na(number) & !is.na(column))) column else number
  })
  plan
}

## The columns on how much to run: the last ones of every plan, blank where not used
how_much <- c(
  "precision_measure",
  "precision_target",
  "sample_size_rule",
  "first",
  "batch",
  "measured_together"
)

check_plan <- function(plan, file) {
  wrong <- function(...) stop(file, ": ", ..., call. = FALSE)
  start <- match("precision_measure", names(plan))
  if (names(plan)[1] != "generate") {
    wrong("the first column must be `generate`")
  }
  if (is.na(start) || !identical(names(plan)[start:length(plan)], how_much)) {
    wrong("the last columns must be ", toString(how_much), ", in this order")
  }
  if (nrow(plan) == 0) {
    wrong("has no rows")
  }
  if ("task" %in% names(plan)) {
    wrong("a column cannot be called `task`")
  }
  if (anyNA(plan[c("generate", "precision_measure")])) {
    wrong("`generate` or `precision_measure` is blank in some rows")
  }
  if (any((plan$precision_measure == "none") != is.na(plan$sample_size_rule))) {
    wrong("`sample_size_rule` must be blank where `precision_measure` is none, and only there")
  }
  whole <- vapply(
    plan[c("first", "batch")],
    function(x) {
      is.numeric(x) && all(x >= 1 & x %% 1 == 0) %in% TRUE
    },
    NA
  )
  if (!all(whole)) {
    wrong("`first` and `batch` must be whole numbers, 1 or more")
  }
  how <- unique(plan[c("measured_together", "precision_measure", "sample_size_rule")])
  if (anyDuplicated(how$measured_together[!is.na(how$measured_together)])) {
    wrong("tasks measured together need the same `precision_measure` and `sample_size_rule`")
  }
}

## The condition of a row, without its blank cells, so a new column for other rows
## leaves this one as it was
condition_of <- function(plan, i) {
  condition <- as.list(plan[i, seq_len(match("precision_measure", names(plan)) - 1), drop = FALSE])
  Filter(Negate(is.na), condition)
}

## flat_r_k3_n60: text as it is, numbers after their column's name
task_name <- function(condition) {
  parts <- Map(
    function(name, value) {
      if (is.character(value)) {
        value
      } else {
        paste0(name, format(value, digits = 15, scientific = FALSE))
      }
    },
    names(condition),
    condition
  )
  gsub("[^A-Za-z0-9._-]+", "-", paste(parts, collapse = "_"))
}

#' Read a plan and its study
#'
#' Checks the two files as [run_plans()] does, and gives what is in them. Useful
#' to try or test a study's functions on their own.
#'
#' @inheritParams run_one
#' @param seed The master seed the functions make their own seeds from.
#' @returns A list with `plan`, a data frame with the name of each `task`;
#'   `conditions`, per task what its functions get as `condition`; and `functions`, an
#'   environment with the study's functions.
#' @family running
#' @export
#' @examples
#' study <- read_study(example_study())
#' names(study$conditions)
#' study$functions$sample_of(study$conditions$sample_of_normal_n10, 1)
read_study <- function(study, seed = 0) {
  file <- plan_file_of(study)
  plan <- read_plan(file)
  conditions <- lapply(seq_len(nrow(plan)), function(i) condition_of(plan, i))
  names(conditions) <- plan$task
  list(plan = plan, conditions = conditions, functions = load_study(file, seed))
}

## A study's functions, in an environment of their own. They find the master seed
## there as `master_seed`.
load_study <- function(plan_file, seed = 0) {
  file <- file.path(dirname(dirname(plan_file)), "studies", sub("csv$", "R", basename(plan_file)))
  functions <- new.env(parent = globalenv())
  functions$master_seed <- as.integer(seed)
  sys.source(file, functions, keep.source = FALSE)
  plan <- read_plan(plan_file)
  for (name in c("analyse", unique(plan$generate), setdiff(plan$precision_measure, "none"))) {
    if (!is.function(functions[[name]])) {
      stop(file, " needs a function ", name, "(), for ", plan_file, call. = FALSE)
    }
  }
  for (name in unique(stats::na.omit(plan$sample_size_rule))) {
    if (!is.function(sample_size_rule(functions, name))) {
      stop(
        "The sample size rule ",
        name,
        "() is not in ",
        file,
        " and not one of ",
        "SimScheduler's: ",
        toString(names(sample_size_rules)),
        call. = FALSE
      )
    }
  }
  functions
}

## The package's own rules for the plan's `sample_size_rule`: how many datasets
## would reach the target? A study can have others, with the same arguments.
sample_size_rules <- list(
  # an MCSE is SD / sqrt(datasets), and the SD stays about the same: half the MCSE
  # takes four times the datasets
  square_root = function(precision, target, datasets) datasets * (precision / target)^2
)

## A study's own sample size rule, or else the package's with that name
sample_size_rule <- function(functions, name) functions[[name]] %||% sample_size_rules[[name]]

## A study by its name, such as "1b_invariance", or by its plan file
plan_file_of <- function(study) {
  if (file.exists(study)) {
    return(study)
  }
  files <- Sys.glob(file.path(c(".", "*"), "plan", paste0(study, ".csv")))
  if (length(files) != 1) {
    stop(length(files), " plans are called ", study, "; give the plan file", call. = FALSE)
  }
  files
}
