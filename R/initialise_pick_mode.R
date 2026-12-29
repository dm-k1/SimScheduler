## =====================================================================
##  Which plan does a mode of run_plans() run, how far, and what is checked at the end?
## =====================================================================

## `small`: a copy of the plan with a few datasets per task, in a temporary folder. `checks`: names
## of criteria in finalise_check_criteria.R. A full run and an estimate need none: they save what
## is done
modes <- list(
  full = list(small = FALSE, only_first_round = FALSE),
  estimate = list(small = FALSE, only_first_round = TRUE),
  smoke = list(
    small = TRUE,
    only_first_round = FALSE,
    checks = c("every_task_done", "tables_made", "same_again", "cost_known")
  ),
  # the time that stand-ins take says nothing
  dry = list(
    small = TRUE,
    only_first_round = FALSE,
    checks = c("every_task_done", "tables_made", "same_again")
  )
)

## Adds to the settings what their mode says, and `runs`: the plan files of each run. The studies of
## a full run share their workers. Small ones run one by one, so a mistake in one of them does not
## stop the others
pick_mode <- function(settings) {
  settings <- c(settings, modes[[settings$mode]])
  study_file <- settings$study
  if (has_data_frame(settings$plans)) {
    study_file <- check_study_file(study_file)
  }
  if (settings$small) {
    settings$folder <- tempfile(paste0(settings$mode, "-run-"))
    settings$max_failed <- 0
    if (has_data_frame(settings$plans)) {
      # the plan of the project stays as it is
      study_file <- copy_study(study_file, file.path(settings$folder, "given"))
    }
  }
  plan_files <- plan_files_of(settings$plans, study_file)
  if (settings$small && anyDuplicated(basename(plan_files))) {
    cli::cli_abort("Two plans have the same name.", call = called_function())
  }
  settings$runs <- if (settings$small) as.list(plan_files) else list(plan_files)
  settings
}

## The files to run; a plan that is a data frame becomes one first
plan_files_of <- function(plans, study_file) {
  if (!has_data_frame(plans)) {
    if (length(plans) == 0) {
      cli::cli_abort("Give at least one plan.", call = called_function())
    }
    return(vapply(unlist(plans), plan_file_of, "", USE.NAMES = FALSE))
  }
  if (length(plans) > 1) {
    cli::cli_abort(
      "A plan that is a data frame runs alone.",
      call = called_function()
    )
  }
  name <- sub("[.]R$", ".csv", basename(study_file))
  write_plan(
    plans[[1]],
    file.path(dirname(dirname(study_file)), "plan", name)
  )
}

has_data_frame <- function(plans) any(vapply(plans, is.data.frame, NA))

## The study's R file, with its whole path. Its plan is saved in the folder next
## to studies/, and from there the study is found again. So in another folder,
## another file could run than the one that was given
check_study_file <- function(file) {
  is_text <- is.character(file) && length(file) == 1
  if (!is_text || !file.exists(file) || dir.exists(file)) {
    cli::cli_abort(
      "A plan that is a data frame runs with its R file in {.arg study}.",
      call = called_function()
    )
  }
  if (!grepl("^([/~\\\\]|[A-Za-z]:)", file)) {
    file <- file.path(getwd(), file)
  }
  file <- gsub("/([.]/)+", "/", file)
  if (basename(dirname(file)) != "studies" || !endsWith(file, ".R")) {
    cli::cli_abort(
      c(
        "The study must be in a folder {.file studies}, as {.file studies/<study>.R}, not {.file {file}}.",
        i = "Its plan and results are saved next to that folder."
      ),
      call = called_function()
    )
  }
  file
}


## ---- A small copy ------------------------------------------------------------------------

## The study's file, for a plan that has no file of its own
copy_study <- function(study_file, folder) {
  dir.create(file.path(folder, "studies"), recursive = TRUE)
  copy <- file.path(folder, "studies", basename(study_file))
  file.copy(study_file, copy)
  copy
}

## The plan with a few datasets per task, and the study with the stand-ins at its end. The
## working folder stays the same, so the study finds the files it sources.
copy_small <- function(plan_file, folder, replace, datasets) {
  read_plan(plan_file) # an error here names the real file
  plan <- read_columns(plan_file)
  plan$first <- ifelse(plan$target_type == "count", NA, datasets)
  plan$target <- ifelse(plan$target_type == "count", datasets, 1e6)
  plan$batch <- 1
  copy <- file.path(folder, "plan", basename(plan_file))
  write_plan(plan, copy)

  code <- readLines(study_file_of(plan_file), warn = FALSE)
  if (length(replace) > 0) {
    stand_ins <- file.path(normalizePath(folder), "stand_ins.rds")
    saveRDS(replace, stand_ins)
    code <- c(
      code,
      sprintf("SimScheduler:::use_stand_ins(%s)", deparse1(stand_ins))
    )
  }
  dir.create(file.path(folder, "studies"), showWarnings = FALSE)
  writeLines(code, study_file_of(copy))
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
