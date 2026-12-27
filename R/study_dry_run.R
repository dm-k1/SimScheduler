#' Try a study without its slow functions
#'
#' Goes through whole studies in seconds, before you run them. Every task of the plan
#' gets a few datasets, and the functions that take long, such as a fit with
#' Stan, are replaced by quick stand-ins that you give. Everything around them is
#' real: making the data, the queue, saving, measuring the precision, and the results
#' tables.
#'
#' It finds errors in the study's code and in what one step hands to the next. It
#' does not test the functions you replace, and the numbers mean nothing. For that,
#' run a small plan with the real functions.
#'
#' For each study it checks that:
#'
#' * the plan and its functions fit together, and no dataset fails;
#' * the function in `target_type` gives a usable precision;
#' * `summarise_study()` makes its tables;
#' * a dataset gives the same results when it is run again.
#'
#' It works in a temporary folder: nothing in your project changes. The target is so
#' wide that the first datasets are enough.
#'
#' @param ... The studies: plan files, or names as in [run_one()].
#' @param replace A named list of stand-ins: `list(slow_fit = function(...) 1)`
#'   replaces `slow_fit()` wherever the studies call it. This can be a function of
#'   the study or one of a package, when it is called without `package::`. A
#'   stand-in must return what the real one does, with the same columns. Give
#'   random numbers: with constant ones an MCSE or an SD can be 0.
#' @param datasets Datasets per task, at least 2. A spread needs a few more than a mean.
#' @param workers As in [run_plans()]. `0` is quickest; with `1` it also tries whether
#'   the study works in another R process.
#' @returns The results tables of each study, invisibly. It is an error when a study
#'   has a problem; the other studies are tried first.
#' @family running
#' @export
#' @examples
#' plan <- example_study()
#' tables <- dry_run(plan)
#'
#' # with a stand-in for a slow function, here t.test()
#' dry_run(plan, replace = list(
#'   t.test = function(x) list(conf.int = mean(x) + c(-1, 1) * runif(1))
#' ))
dry_run <- function(..., replace = list(), datasets = 4, workers = 0) {
  check_no_names(...)
  plan_files <- vapply(c(...), plan_file_of, "")
  if (length(plan_files) == 0) {
    stop("Give at least one study", call. = FALSE)
  }
  if (!is.numeric(datasets) || length(datasets) != 1 || !(datasets %in% 2:1000)) {
    stop("`datasets` must be a whole number, 2 or more", call. = FALSE)
  }
  functions <- vapply(replace, is.function, NA)
  if (length(replace) > 0 && (is.null(names(replace)) || !all(nzchar(names(replace)), functions))) {
    stop("`replace` must be a list of functions, each with the name it replaces", call. = FALSE)
  }

  folder <- tempfile("dry-run-")
  on.exit(unlink(folder, recursive = TRUE))
  studies <- sub("[.]csv$", "", basename(plan_files))
  outcomes <- Map(
    function(file, number) {
      outcome <- tryCatch(
        dry_run_study(file, file.path(folder, number), replace, datasets, workers),
        error = function(e) list(problem = rlang::cnd_message(e))
      )
      name <- studies[[number]]
      message(name, ": ", if (is.null(outcome$problem)) "fine" else outcome$problem)
      outcome
    },
    plan_files,
    seq_along(plan_files)
  )

  problems <- !vapply(lapply(outcomes, `[[`, "problem"), is.null, NA)
  if (any(problems)) {
    stop("The dry run found a problem in ", toString(studies[problems]), call. = FALSE)
  }
  not_there <- setdiff(names(replace), unlist(lapply(outcomes, `[[`, "replaced")))
  if (length(not_there) > 0) {
    message("Not used, because no study has a function with that name: ", toString(not_there))
  }
  tables <- lapply(outcomes, `[[`, "tables")
  names(tables) <- studies
  invisible(tables)
}

## One study in a folder of its own: list(tables, replaced), or an error that says what
## is wrong
dry_run_study <- function(plan_file, folder, replace, datasets, workers) {
  plan_file <- copy_for_dry_run(plan_file, folder, replace, datasets)
  # a warning about so few datasets, or about made-up numbers, says nothing
  suppressWarnings({
    progress <- suppressMessages(
      run_plans(plan_file, workers = workers, budget = Inf, max_failed = 0)
    )
    wrong <- progress[progress$status != "done", ]
    if (nrow(wrong) > 0) {
      stop(wrong$task[1], ": ", first_error(plan_file, wrong$task) %||% wrong$status[1])
    }
    tables <- tryCatch(
      summarise_plan(plan_file),
      error = function(e) stop("summarise_study(): ", rlang::cnd_message(e))
    )
    task <- progress$task[1]
    method <- if (!is.na(progress$method[1])) progress$method[1]
    saved <- read_batch(plan_file, task, 1, method)
    again <- rerun_batch(plan_file, task, 1, method)
  })
  if (!isTRUE(all.equal(saved$results, again$results))) {
    stop(task, ": a dataset does not give the same results when it is run again")
  }
  replaced <- Filter(
    function(name) exists(name, load_study(plan_file), mode = "function"),
    names(replace)
  )
  list(tables = tables, replaced = replaced)
}

## The plan with a few datasets per task, and the study with the stand-ins at its end. The
## working folder stays the same, so the study finds the files it sources.
copy_for_dry_run <- function(plan_file, folder, replace, datasets) {
  read_plan(plan_file) # an error here names the real file
  plan <- read_columns(plan_file)
  plan$first <- ifelse(plan$target_type == "count", NA, datasets)
  plan$target <- ifelse(plan$target_type == "count", datasets, 1e6)
  plan$batch <- 1
  copy <- file.path(folder, "plan", basename(plan_file))
  write_plan(plan, copy)

  study <- file.path("studies", sub("csv$", "R", basename(plan_file)))
  code <- readLines(file.path(dirname(dirname(plan_file)), study), warn = FALSE)
  if (length(replace) > 0) {
    stand_ins <- file.path(normalizePath(folder), "stand_ins.rds")
    saveRDS(replace, stand_ins)
    code <- c(code, sprintf("SimScheduler:::use_stand_ins(%s)", deparse1(stand_ins)))
  }
  dir.create(file.path(folder, "studies"))
  writeLines(code, file.path(folder, study))
  copy
}

## Called at the end of a study's file: puts the stand-ins among its functions, where they
## come before those of a package. Only for functions that this study can call.
use_stand_ins <- function(file, functions = parent.frame()) {
  stand_ins <- readRDS(file)
  for (name in names(stand_ins)) {
    if (exists(name, functions, mode = "function")) {
      assign(name, stand_ins[[name]], functions)
    }
  }
}

## Why the first dataset that failed did so (NULL: none failed)
first_error <- function(plan_file, tasks) {
  for (task in open_study(plan_file)$tasks) {
    error <- stats::na.omit(task$datasets$error)
    if (task$name %in% tasks && length(error) > 0) {
      return(error[[1]])
    }
  }
}
