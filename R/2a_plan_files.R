## =====================================================================
##  Reading a study's two files: the plan (CSV) and its functions (R), with a check of
##  both
## =====================================================================

## ---- The plan ----------------------------------------------------------------------------

## The files to run; a plan that is a data frame becomes one first
plan_files_of <- function(plans, study) {
  if (!any(vapply(plans, is.data.frame, NA))) {
    return(unlist(plans))
  }
  if (length(plans) > 1 || is.null(study) || !file.exists(study)) {
    stop("A plan that is a data frame runs alone, with its R file in `study`", call. = FALSE)
  }
  name <- sub("[.]R$", ".csv", basename(study))
  write_plan(plans[[1]], file.path(dirname(dirname(study)), "plan", name))
}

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

## A plan as a table, with the columns that may be left out. Text stays text (a column of
## only "true" too) and numbers are doubles
read_plan <- function(file) {
  plan <- read_columns(file)
  check_plan(plan, file)
  plan[setdiff(how_much, names(plan))] <- NA
  plan$task <- vapply(seq_len(nrow(plan)), function(i) task_name(plan, i), "")
  same <- duplicated(tolower(plan$task))
  if (any(same)) {
    stop(file, ": two rows have the same arguments: ", toString(plan$task[same]))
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

## The columns on how much to run. All others are the function, its arguments and labels
how_much <- c(
  "target_type",
  "target",
  "sample_size_rule",
  "first",
  "batch",
  "measured_together"
)

check_plan <- function(plan, file) {
  wrong <- function(...) stop(file, ": ", ..., call. = FALSE)
  lacking <- setdiff(c("function_name", "target_type", "target", "batch"), names(plan))
  if (length(lacking) > 0) {
    wrong("has no column ", toString(lacking))
  }
  known <- names(plan) %in% c("function_name", how_much) | grepl("^(arg|label)_.", names(plan))
  if (!all(known)) {
    wrong(
      "the names of other columns must begin with arg_ or label_: ",
      toString(names(plan)[!known])
    )
  }
  short <- names(for_results(plan))
  taken <- short[duplicated(short) | short %in% c("task", "dataset", "master_seed", how_much)]
  if (length(taken) > 0) {
    wrong("two columns would be called `", taken[1], "` in the results")
  }
  if (nrow(plan) == 0) {
    wrong("has no rows")
  }
  if (anyNA(plan[c("function_name", "target_type", "target")])) {
    wrong("`function_name`, `target_type` or `target` is blank in some rows")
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
  if (!all(is.na(plan$first[count]))) {
    wrong("`first` must be blank for a count")
  }
  how <- unique(plan[c("measured_together", "target_type", "sample_size_rule")])
  if (anyDuplicated(how$measured_together[!is.na(how$measured_together)])) {
    wrong("tasks measured together need the same `target_type` and `sample_size_rule`")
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

## t_interval_skewed_n10: text as it is, numbers after their argument's name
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
  name <- paste(c(plan$function_name[i], parts), collapse = "_")
  gsub("[^A-Za-z0-9._-]+", "-", name)
}

## A row as it is in the results: the function, its arguments and the labels, without the
## beginnings of their names
for_results <- function(row) {
  row <- row[setdiff(names(row), c(how_much, "task"))]
  names(row) <- sub("^(arg|label)_", "", names(row))
  row
}


## ---- The study's functions ---------------------------------------------------------------

## Before anything runs: does the function take what the plan gives it?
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
  own <- unique(c(
    plan$function_name,
    setdiff(plan$target_type, c("count", "mcse", "relative_mcse"))
  ))
  for (name in own) {
    if (!is.function(functions[[name]])) {
      stop(file, " needs a function ", name, "(), for ", plan_file, call. = FALSE)
    }
  }
  for (i in seq_len(nrow(plan))) {
    check_arguments(functions[[plan$function_name[i]]], names(arguments_of(plan, i)), plan$task[i])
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
sample_size_rule <- function(functions, name) {
  if (is.na(name)) {
    name <- "square_root"
  }
  functions[[name]] %||% sample_size_rules[[name]]
}
