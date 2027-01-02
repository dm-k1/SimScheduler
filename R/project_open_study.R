## =====================================================================
##  Opening a study: its tasks, its functions and what is saved of it, together
## =====================================================================

## A study with its tasks as they are now, from its plan, its functions and the
## saved batches. `given`: from project_given() or project_find(). `seed`: the
## master seed; NULL: that of the saved batches. How many datasets a
## task must have is for track_tasks.R: here it is what its target starts with
open_study <- function(given, seed = NULL) {
  name <- given$name
  project <- given$project
  folder <- in_project(project, "batches", name)
  first <- first_saved_batch(folder)
  seed <- same_master_seed(seed, first$master_seed, folder)
  simulation <- load_study(given, seed)
  plan <- with_methods(make_plan(simulation), simulation)
  results <- in_project(project, "results")
  list(
    name = name,
    given = given,
    project = project,
    seed = seed,
    old_seeds = !is.null(first) &&
      !identical(first$seeds_made_with, seeds_made_with),
    folder = folder,
    simulation = simulation,
    tasks = tasks_of(plan, simulation, folder),
    progress_file = in_project(project, "progress", paste0(name, ".csv")),
    logs_folder = in_project(project, "logs"),
    results_folder = results,
    results_file = file.path(results, "per_dataset", paste0(name, ".csv")),
    tables_folder = file.path(results, "tables", name),
    receipt_file = file.path(results, "receipts", paste0(name, ".md")),
    plan_file = file.path(results, "receipts", paste0(name, ".csv"))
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
        i = "{.code read_results()} and {.code summarise_results()} still work.",
        i = "Move or delete that folder to run the study from the start."
      ),
      call = called_function()
    )
  }
}

## Every task of a study, by its name. `plan`: with a row per method
tasks_of <- function(plan, simulation, folder) {
  tasks <- lapply(seq_len(nrow(plan)), function(i) {
    task <- task_of(plan, i, simulation, folder)
    batches <- read_batches(task$folder)
    task$datasets <- datasets_so_far(batches)
    task$batches <- as.integer(names(batches)) # the numbers that are taken
    task$wanted <- task$round <- task$target$starts_with(task$row)
    task
  })
  names(tasks) <- paste0(basename(folder), "/", plan$id)
  tasks
}

## What a row of the plan says about a task
task_of <- function(plan, i, simulation, folder) {
  row <- plan[i, ]
  study <- basename(folder)
  list(
    name = row$setting,
    id = row$id,
    study = study,
    study_folder = folder,
    folder = file.path(folder, row$id),
    same_datasets = paste0(study, "/", plan$id[plan$setting == row$setting]),
    row = row,
    fns = functions_of(row, simulation),
    target = target_of(simulation$measures[[row$precision_measure]]),
    arguments = arguments_of(plan, i),
    taken = taken_columns(row),
    group = paste0(study, "/", row$setting),
    batch = row$batch,
    max_failed = row$max_failed,
    # only of a small copy
    batch_sizes = simulation$batch_sizes
  )
}

## Every dataset that has run. One that failed and later succeeded counts once,
## as succeeded
datasets_so_far <- function(batches) {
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
  datasets[!duplicated(datasets$dataset), ]
}
