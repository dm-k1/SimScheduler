## =====================================================================
##  What does a mode of run_simulations() run, how far, and what is checked at
##  the end?
## =====================================================================

## `small`: a copy of the study with a few datasets per task, in a temporary
## folder. `checks`: names of criteria in finalise_check_criteria.R. A full run
## and an estimate need none: they save what is done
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

## Adds to the settings what their mode says, and `runs`: the files of each run.
## The studies of a full run share their workers. Small ones run one by one, so
## a mistake in one of them does not stop the others
pick_mode <- function(settings) {
  settings <- c(settings, modes[[settings$mode]])
  if (length(settings$studies) == 0) {
    cli::cli_abort("Give at least one study.", call = called_function())
  }
  files <- vapply(
    unlist(settings$studies),
    study_file_of,
    "",
    USE.NAMES = FALSE
  )
  if (settings$small) {
    settings$folder <- tempfile(paste0(settings$mode, "-run-"))
    settings$max_failed_datasets <- 0
    if (anyDuplicated(basename(files))) {
      cli::cli_abort(
        "Two studies have the same name.",
        call = called_function()
      )
    }
  }
  settings$runs <- if (settings$small) as.list(files) else list(files)
  settings
}


## ---- A small copy -----------------------------------------------------------

## The study in another project folder, with what makes it small. The working
## folder stays the same, so the study finds the files it sources. Its plan
## is the one in the project folder that it came from
copy_small <- function(study_file, folder, replace) {
  copy <- file.path(folder, "studies", basename(study_file))
  dir.create(dirname(copy), recursive = TRUE, showWarnings = FALSE)
  file.copy(study_file, copy)
  small <- list(
    replace = replace,
    project = normalizePath(project_of(study_file))
  )
  saveRDS(small, small_run_file(copy))
  copy
}

small_run_file <- function(study_file) {
  file.path(project_of(study_file), "small_run.rds")
}

## NULL for a study that is not a small copy
read_small_run <- function(study_file) {
  file <- small_run_file(study_file)
  if (file.exists(file)) readRDS(file)
}

## The simulation with the stand-ins, and only the first setting of each task,
## with all methods: a batch of two datasets and a batch of one. A batch of two
## shows that a dataset does not depend on the one before it. The stand-ins come among the study's `functions`, before those of a package. Only for
## functions that this study can call
small_simulation <- function(simulation, small, functions) {
  for (name in names(small$replace)) {
    if (exists(name, functions, mode = "function")) {
      assign(name, small$replace[[name]], functions)
    }
  }
  # again, because a stand-in can be one of the functions in it
  again <- attr(simulation, "again")
  simulation <- eval(again$call, again$env)
  plan <- simulation$plan[!duplicated(simulation$plan$task), , drop = FALSE]
  rownames(plan) <- NULL
  sizes <- c(2, 1)
  counted <- plan$precision_measure == "measure_count"
  plan$target <- ifelse(counted, sum(sizes), 1e6)
  plan$first_datasets <- ifelse(counted, 0, sum(sizes))
  # so that the first round has exactly these; batches_of() divides them
  plan$batch <- 1
  simulation$plan <- plan
  simulation$batch_sizes <- sizes
  simulation
}
