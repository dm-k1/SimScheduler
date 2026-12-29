## =====================================================================
##  Opening a study: its plan, its functions and what is saved of it, together
## =====================================================================

## A study with its tasks as they are now, from the plan and the saved batches.
## `seed`: the master seed; NULL: that of the saved batches. How many datasets a
## task must have is for track_tasks.R: here it is what its target starts with
open_study <- function(plan_file, seed = NULL, retry_failed = FALSE) {
  name <- sub("[.]csv$", "", basename(plan_file))
  project <- dirname(dirname(plan_file))
  folder <- file.path(project, "batches", name)
  plan <- read_plan(plan_file)
  first <- first_saved_batch(folder)
  seed <- same_master_seed(seed, first$master_seed, folder)
  functions <- load_study(plan_file, seed)
  plan <- with_methods(plan, functions)
  list(
    name = name,
    plan_file = plan_file,
    seed = seed,
    old_seeds = !is.null(first) &&
      !identical(first$seeds_made_with, seeds_made_with),
    folder = folder,
    functions = functions,
    tasks = tasks_of(plan, functions, folder, retry_failed),
    progress_file = file.path(project, "progress", paste0(name, ".csv")),
    results_file = file.path(
      project,
      "results",
      "per_dataset",
      paste0(name, ".csv")
    ),
    tables_folder = file.path(project, "results", "tables", name),
    versions_file = file.path(
      project,
      "results",
      "versions",
      paste0(name, ".txt")
    )
  )
}

## The master seed to use: batches of two master seeds are not mixed
same_master_seed <- function(seed, saved, folder) {
  seed <- seed %||% saved %||% 0
  if (!is.null(saved) && saved != seed) {
    cli::cli_abort(
      c(
        "{.file {folder}} has batches with master seed {saved}, not {seed}.",
        i = "Move or delete that folder to run the study with another seed."
      ),
      call = called_function()
    )
  }
  seed
}

## Batches from before the present way to make seeds can be read, but not
## continued or made again
check_seeds_made_with <- function(opened) {
  if (opened$old_seeds) {
    cli::cli_abort(
      c(
        "{.file {opened$folder}} has batches from an older SimScheduler, which made other seeds.",
        i = "{.code read_results()} and {.code summarise_plan()} still work.",
        i = "Move or delete that folder to run the study from the start."
      ),
      call = called_function()
    )
  }
}

## Every task of a study, by its name. `plan`: with a row per method
tasks_of <- function(plan, functions, folder, retry_failed) {
  tasks <- lapply(seq_len(nrow(plan)), function(i) {
    task <- task_of(plan, i, functions, folder)
    batches <- read_batches(task$folder)
    task$datasets <- datasets_so_far(batches, retry_failed)
    task$batches <- as.integer(names(batches)) # the numbers that are taken
    task$wanted <- task$round <- task$target$starts_with(task$row)
    task
  })
  names(tasks) <- paste0(basename(folder), "/", plan$id)
  tasks
}

## What a row of the plan says about a task
task_of <- function(plan, i, functions, folder) {
  row <- plan[i, ]
  study <- basename(folder)
  group <- if (is.na(row$measured_together)) row$task else row$measured_together
  list(
    name = row$task,
    id = row$id,
    study = study,
    study_folder = folder,
    folder = file.path(folder, row$id),
    same_datasets = paste0(study, "/", plan$id[plan$task == row$task]),
    row = row,
    fns = functions_of(row, functions),
    target = target_of(row$target_type, functions),
    arguments = arguments_of(plan, i),
    taken = taken_columns(row),
    group = paste0(study, "/", group),
    batch = row$batch
  )
}

## Every dataset that has run. One that failed and later succeeded counts once,
## as succeeded. With retry_failed, the failed ones count as not run.
datasets_so_far <- function(batches, retry_failed) {
  datasets <- dplyr::bind_rows(
    data.frame(
      dataset = numeric(),
      seed = numeric(),
      seconds = numeric(),
      error = character(),
      warning = character()
    ),
    unname(lapply(batches, `[[`, "datasets"))
  )
  datasets <- datasets[order(datasets$dataset, !is.na(datasets$error)), ]
  datasets <- datasets[!duplicated(datasets$dataset), ]
  if (retry_failed) datasets[is.na(datasets$error), ] else datasets
}
