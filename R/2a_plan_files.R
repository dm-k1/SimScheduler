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


## ---- The study's functions ---------------------------------------------------------------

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
