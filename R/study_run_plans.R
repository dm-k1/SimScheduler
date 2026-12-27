#' Run simulation studies until they are precise enough
#'
#' Runs the tasks of one or more plans on several workers. A task is a row of a
#' plan, a batch some of its datasets, and a group the tasks that are measured
#' together (most often one). With `methods` in the plan, every method is a task of
#' its own, and those of a row are always measured together. When the last batch of a group is back, its
#' precision is measured. If that is not enough, the datasets it still lacks
#' join the end of the queue. No group waits for another.
#'
#' When you change a target, the next run measures again from `first` datasets on. It uses the
#' saved batches, so nothing runs twice.
#'
#' Every batch is saved in `batches/` in the project folder, so a run that
#' stopped goes on where it was when you call `run_plans()` again. `progress/`
#' shows how far each task is, and a study whose tasks are all done gets its
#' final table in `results/per_dataset/` (see [save_results()]).
#'
#' @section When the code changes:
#' Before anything runs, the code of each task, its arguments and the versions of
#' the packages it uses are compared with those its saved batches were made
#' with. If they differ the run stops, says what changed, and leaves the batches
#' alone. What is compared, and what is not, is in the help of
#' [cached::cached()].
#'
#' @param ... The studies: plan files (CSV), or names as in [run_one()]; see [plans]. Or
#'   one plan as a data frame, with `study`.
#' @param study For a plan that is a data frame: the study's R file,
#'   `studies/<study>.R`. The plan is saved as `plan/<study>.csv` next to it,
#'   over the one that is there, and that file is what runs.
#' @param seed The master seed, one whole number: every other seed is made from
#'   it. Another one repeats the whole simulation with fresh random numbers.
#' @param workers How many batches run at the same time, each in an R process of
#'   its own. `0`: one by one in this process, for finding an error.
#' @param budget Core hours, over all runs so far. The run stops when what it
#'   has spent and still expects is more; what is running is finished and saved.
#' @param cores_per_batch The cores one batch keeps busy, to count core hours.
#' @param extra What the results also depend on and the code does not show, such
#'   as a program's version.
#' @param max_failed A task with more failed datasets than this is set aside.
#'   Failed datasets do not count: others take their place.
#' @param max_lost How often a batch may lose its worker (a crash) or take too long before its
#'   group is set aside.
#' @param max_minutes How long one batch may take, for a fit that never ends. Then it is stopped
#'   and counts as lost. Take it much longer than a batch needs: a dataset that is only slow
#'   should not be left out. Not used with `workers = 0`.
#' @param retry_failed Run the datasets that failed in earlier runs again?
#' @param first_round_only Measure every group once and only report what it
#'   still needs? Useful to see what a study will cost.
#' @param log_folder Folder for what the workers print. `NULL`: not kept.
#' @returns The progress table, invisibly: a row per task (and method) with its status, how
#'   many datasets it was given, how many failed or gave a warning, and how precise it is.
#'   [read_batch()] has the errors and warnings themselves.
#' @family running
#' @export
#' @examples
#' plan <- example_study()
#' progress <- run_plans(plan, workers = 0, budget = 1)
#' progress[c("task", "status", "asked_for", "precision", "target")]
#' summarise_plan(plan)
run_plans <- function(
  ...,
  study = NULL,
  seed = 0,
  workers,
  budget,
  cores_per_batch = 1,
  extra = NULL,
  max_failed = 5,
  max_lost = 3,
  max_minutes = Inf,
  retry_failed = FALSE,
  first_round_only = FALSE,
  log_folder = NULL
) {
  check_no_names(...)
  check_master_seed(seed)
  check_settings(
    workers = workers,
    budget = budget,
    cores_per_batch = cores_per_batch,
    max_failed = max_failed,
    max_lost = max_lost,
    max_minutes = max_minutes,
    retry_failed = retry_failed,
    first_round_only = first_round_only
  )
  settings <- list(
    max_failed = max_failed,
    max_lost = max_lost,
    max_minutes = max_minutes,
    first_round_only = first_round_only,
    log_folder = log_folder
  )
  run <- new_run(plan_files_of(list(...), study), seed, retry_failed, cores_per_batch, settings)

  check_code(run, extra)
  for (study in run$studies) {
    save_asked_for(run, study$folder)
  }
  for (group in names(run$groups)) {
    next_step(run, group)
  }
  if (length(run$queue) > 0) {
    work(run, workers, budget)
  }
  write_progress(run)
  report(run)
  progress <- progress_of(run)
  for (study in run$studies) {
    if (all(progress$status[progress$study == study$name] == "done")) {
      message(study$name, ": all results in ", save_results(study$plan_file))
    }
  }
  invisible(progress)
}

## The files to run; a plan that is a data frame becomes one first
plan_files_of <- function(plans, study) {
  if (!any(vapply(plans, is.data.frame, NA))) {
    if (length(plans) == 0) {
      stop("Give at least one plan", call. = FALSE)
    }
    return(vapply(unlist(plans), plan_file_of, "", USE.NAMES = FALSE))
  }
  if (length(plans) > 1 || is.null(study) || !file.exists(study)) {
    stop("A plan that is a data frame runs alone, with its R file in `study`", call. = FALSE)
  }
  name <- sub("[.]R$", ".csv", basename(study))
  write_plan(plans[[1]], file.path(dirname(dirname(study)), "plan", name))
}

## Everything about a run, in an environment that the queue changes as it goes
new_run <- function(plan_files, seed, retry_failed, cores_per_batch, settings) {
  run <- new.env()
  run$seed <- seed
  run$cores_per_batch <- cores_per_batch
  run$settings <- settings
  run$studies <- lapply(
    plan_files,
    open_study,
    seed = seed,
    retry_failed = retry_failed,
    to_run = TRUE
  )
  for (study in run$studies) {
    check_seeds_made_with(study)
  }
  names(run$studies) <- vapply(run$studies, `[[`, "", "folder")
  run$tasks <- do.call(c, unname(lapply(run$studies, `[[`, "tasks")))
  if (anyDuplicated(names(run$tasks))) {
    stop("Two plans have the same name", call. = FALSE)
  }
  group <- vapply(run$tasks, `[[`, "", "group")
  run$groups <- split(names(run$tasks), factor(group, unique(group)))
  run$status <- lapply(run$groups, function(ids) list(state = "waiting"))
  run$queue <- list() # batches waiting for a worker
  run$running <- list() # batches at a worker
  run
}

## A wrong setting is an error before anything runs. `Inf` is allowed: no limit
check_settings <- function(
  workers,
  budget,
  cores_per_batch,
  max_failed,
  max_lost,
  max_minutes,
  retry_failed,
  first_round_only
) {
  must <- function(name, value, ok, what) {
    if (!(is.numeric(value) && length(value) == 1 && ok(value) %in% TRUE)) {
      stop("`", name, "` must be ", what, call. = FALSE)
    }
  }
  whole <- function(x) x == round(x)
  must("workers", workers, function(x) x >= 0 && x < Inf && whole(x), "a whole number, 0 or more")
  must("budget", budget, function(x) x >= 0, "one number of core hours, 0 or more")
  must("cores_per_batch", cores_per_batch, function(x) x > 0 && x < Inf, "one number above 0")
  must("max_failed", max_failed, function(x) x >= 0 && whole(x), "a whole number, 0 or more")
  must("max_lost", max_lost, function(x) x >= 1 && whole(x), "a whole number, 1 or more")
  must("max_minutes", max_minutes, function(x) x > 0, "one number above 0")
  yes_or_no <- list(retry_failed = retry_failed, first_round_only = first_round_only)
  for (name in names(yes_or_no)) {
    if (!isTRUE(yes_or_no[[name]]) && !isFALSE(yes_or_no[[name]])) {
      stop("`", name, "` must be TRUE or FALSE", call. = FALSE)
    }
  }
}

## A misspelled argument ends up in `...`, where it would be taken for a study
check_no_names <- function(...) {
  names <- setdiff(names(list(...)), "")
  if (length(names) > 0) {
    stop(
      "There is no argument `",
      names[1],
      "`. Is it misspelled? Studies are given without a name",
      call. = FALSE
    )
  }
}
