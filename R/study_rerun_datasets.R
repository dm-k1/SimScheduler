#' Run datasets again
#'
#' Makes these datasets of one setting again and analyses them, with the seeds they
#' have in a run and the present code. Use it to find out why a dataset failed,
#' to look at its data, or to see what a change in the code does. It works for
#' any dataset, also one that never ran, and while a run is busy. What a run
#' saved in `batches/` always stays as it is.
#'
#' When the code or the arguments of the setting have changed since its batches
#' were saved, you get a warning. The datasets run all the same, and
#' `compared` says what the change does to them. As when a study goes on, a
#' difference in `other`, such as a time, does not count.
#'
#' @section When a dataset fails:
#' The others go on, and you get a warning. `errors` has the error itself, and
#' its `trace` the calls that led to it. `data` also has the data on which
#' an analysis failed, so you can try it by hand. With `workers = 0` everything
#' runs in your own R session, so [browser()] and [debug()] work too. The option
#' `error = recover` does not, because the error is caught.
#'
#' @param study The name of the study, seen from the folder where it ran: it is
#'   then as in its last run, such as `"t_interval"`. Or the path of its CSV file:
#'   then the plan and the R file are used as they are now. From another folder:
#'   the path of its folder in `batches/`, such as
#'   `"~/project/batches/t_interval"`. A function that came from your session is
#'   used as it is there now, and otherwise as it was in the last run.
#' @param setting The name of one setting, as in the column `setting` of the
#'   results.
#' @param datasets The numbers of the datasets, as in the column `dataset`.
#' @param method For a study with `methods`: one of them. `NULL`: all.
#' @param seed The master seed that the study ran with. Only needed when nothing
#'   is saved of it in `batches/`, such as when you have just its CSV file and its
#'   R file. The receipt of the study has it: `results/receipts/<study>.md`. With
#'   saved batches it is theirs, and another one is an error.
#' @param workers How many datasets, or batches of them, run at the same time. 0
#'   is your own R session.
#' @param save_results,save_data Save `results` as `results.csv`, or the data as
#'   `data.rds`? They come in `reruns/<study>/<date and time>/` in the project
#'   folder. `data.rds` is a list with the `study`, `setting`, `master_seed` and
#'   `data`.
#' @returns A list with
#'   * `data`: what `generate` made, a list by the number of the dataset, such
#'     as `data[["7"]]`. Every method gets the same data.
#'   * `results`: a table with the same columns as [read_results()]. A dataset
#'     that failed is a row with the reason in `error`.
#'   * `compared`: for each dataset, and each method, if it is the same as what
#'     is saved.
#'   * `datasets`: for each dataset its seed, seconds, error (`NA`: it
#'     succeeded) and warnings (`NA`: none), as in [read_batch()].
#'   * `errors`: the errors themselves, by the number of the dataset. With
#'     `methods` by `<method>/<dataset>`.
#' @family results
#' @export
#' @examples
#' old <- setwd(example_study())
#' simulation("plan/t_interval.csv", workers = 0)
#' again <- rerun_datasets("t_interval", "sample_of_skewed_n10_mean1", c(3, 7))
#' again$data[["7"]]
#' again$results
#' again$compared
#' setwd(old)
rerun_datasets <- function(
  study,
  setting,
  datasets,
  method = NULL,
  seed = NULL,
  workers = 0,
  save_results = FALSE,
  save_data = FALSE
) {
  datasets <- check_datasets(datasets)
  check_rerun_settings(workers, save_results, save_data)
  given <- project_find(study, parent.frame())
  check_seed_known(given, seed)
  opened <- open_study(given, seed)
  check_seeds_made_with(opened)
  tasks <- find_tasks(opened, setting, method)
  warn_about_other_code(tasks)

  batches <- rerun_on_workers(opened, tasks, datasets, workers)
  again <- list(
    data = data_made(batches, datasets),
    results = results_again(tasks, batches),
    compared = compare_with_saved_batches(tasks, batches, datasets),
    datasets = per_method(tasks, lapply(batches, datasets_in)),
    errors = errors_in(tasks, batches)
  )
  tell_rerun(again)
  save_rerun(opened, setting, again, save_results, save_data)
  again
}

#' Read a saved batch
#'
#' Gives a batch as it was saved. Its `datasets` say which ones it had: with
#' [rerun_datasets()] they run again.
#'
#' @inheritParams rerun_datasets
#' @param number The number of the batch.
#' @param method For a study with `methods`: which of them.
#' @returns A list with `results`, `measured` (which of its columns were in
#'   `measured`), and `datasets`: per dataset its
#'   seed, seconds, error (`NA`: it succeeded) and warnings (`NA`: none).
#'   Also the `master_seed` and `seeds_made_with`, how seeds were made from it.
#' @family results
#' @export
#' @examples
#' old <- setwd(example_study())
#' simulation("plan/t_interval.csv", workers = 0)
#' batch <- read_batch("t_interval", "sample_of_skewed_n10_mean1", 1)
#' batch$datasets
#' setwd(old)
read_batch <- function(study, setting, number, method = NULL) {
  opened <- open_study(project_find(study, parent.frame()))
  batches <- read_batches(find_one_task(opened, setting, method)$folder)
  batches[[as.character(number)]] %||%
    cli::cli_abort(
      "There is no batch {number}. There are: {names(batches)}.",
      call = called_function()
    )
}


## ---- Checking ---------------------------------------------------------------

## Another number, such as 7.5, would silently give a dataset with the wrong
## number. Gives each once, in order
check_datasets <- function(datasets) {
  if (
    length(datasets) == 0 ||
      !rlang::is_integerish(datasets, finite = TRUE) ||
      any(datasets < 1)
  ) {
    cli::cli_abort(
      "{.arg datasets} must be whole numbers, 1 or more.",
      call = called_function()
    )
  }
  sort(unique(as.numeric(datasets)))
}

check_rerun_settings <- function(workers, save_results, save_data) {
  if (!rlang::is_integerish(workers, n = 1, finite = TRUE) || workers < 0) {
    cli::cli_abort(
      "{.arg workers} must be a whole number, 0 or more.",
      call = called_function()
    )
  }
  save <- list(save_results = save_results, save_data = save_data)
  for (name in names(save)) {
    if (!isTRUE(save[[name]]) && !isFALSE(save[[name]])) {
      cli::cli_abort(
        "{.arg {name}} must be TRUE or FALSE.",
        call = called_function()
      )
    }
  }
}

## Without saved batches nothing says which seed it was. Another one silently
## gives other datasets, with nothing to compare them with, so it is no guess
check_seed_known <- function(given, seed) {
  if (!is.null(seed)) {
    return(check_master_seed(seed))
  }
  folder <- in_project(given$project, "batches", given$name)
  if (is.null(first_saved_batch(folder))) {
    cli::cli_abort(
      c(
        "As nothing is saved of {given$name}, give the {.arg seed} that it ran with.",
        i = "It is in the receipt of the study, {.file results/receipts/{given$name}.md}.",
        i = "{.fn simulation} uses 0 when none is given."
      ),
      call = called_function()
    )
  }
}

## It is no reason to stop: to see what a change does is often why they run
## again
warn_about_other_code <- function(tasks) {
  compared <- compare_tasks(tasks)
  if (any(lengths(compared$changed) > 0)) {
    cli::cli_warn(c(
      "The saved batches are of other code or arguments than the study has now, so the results can differ.",
      changes_in_words(compared$changed),
      compared$notes
    ))
  }
}


## ---- Running ----------------------------------------------------------------

## Per task its batches: see run_batch(), with `full`
rerun_on_workers <- function(opened, tasks, datasets, workers) {
  # as long as there are workers, so that they inherit it
  withr::local_envvar(settings_for_workers())
  run <- partial_new(
    tasks,
    asked = lapply(tasks, function(task) datasets),
    seed = opened$seed,
    settings = list(
      workers = workers,
      cores_per_worker = 1
    ),
    full = TRUE
  )
  on.exit(if (!is.null(run$pool)) run$pool$stop())
  lapply(partial_run(run), lapply, lost_as_failed)
}

## When a worker stopped, each dataset of its batch is one that failed
lost_as_failed <- function(batch) {
  if (is.null(batch$lost)) {
    return(batch)
  }
  datasets <- batch$batch$work$datasets
  errors <- lapply(datasets, function(dataset) simpleError(batch$lost))
  names(errors) <- datasets
  list(
    results = data.frame(),
    datasets = data.frame(
      dataset = datasets,
      seed = batch$batch$work$seeds,
      seconds = NA_real_,
      error = batch$lost,
      warning = NA_character_
    ),
    errors = errors
  )
}


## ---- What it gives ----------------------------------------------------------

## The datasets of a task's batches, which can be back in any order
datasets_in <- function(batches) {
  datasets <- dplyr::bind_rows(lapply(batches, `[[`, "datasets"))
  datasets[order(datasets$dataset), ]
}

## By the number of the dataset. Every method has the same data, so those of the
## first one that has them
data_made <- function(batches, datasets) {
  data <- do.call(c, lapply(unlist(unname(batches), FALSE), `[[`, "data"))
  data[intersect(as.character(datasets), names(data))]
}

## As read_results() gives them
results_again <- function(tasks, batches) {
  finalise_one_table(Map(
    function(task, batches) {
      results <- dplyr::bind_rows(lapply(batches, `[[`, "results"))
      datasets <- datasets_in(batches)
      results <- track_add_failed(results, datasets[!is.na(datasets$error), ])
      track_add_plan(results[order(results$dataset), ], task)
    },
    tasks,
    batches
  ))
}

errors_in <- function(tasks, batches) {
  errors <- Map(
    function(task, batches) {
      errors <- do.call(c, lapply(batches, `[[`, "errors"))
      errors <- errors[order(as.numeric(names(errors)))]
      method <- method_of(task)
      if (!is.null(method) && length(errors) > 0) {
        names(errors) <- paste0(method, "/", names(errors))
      }
      errors
    },
    tasks,
    batches
  )
  do.call(c, unname(errors))
}

## The tables of several tasks below each other, with the method before it when
## the study has them
per_method <- function(tasks, tables) {
  each <- Map(
    function(task, table) {
      method <- method_of(task)
      if (is.null(method)) {
        return(table)
      }
      cbind(method = rep(method, nrow(table)), table)
    },
    tasks,
    tables
  )
  each <- dplyr::bind_rows(unname(each))
  rownames(each) <- NULL
  each
}

## NULL in a study without methods, which can have an argument `method` itself
method_of <- function(task) {
  if (!is.null(task$fns$method)) task$arguments[["method"]]
}


## ---- Comparing with what is saved -------------------------------------------

compare_with_saved_batches <- function(tasks, batches, datasets) {
  compared <- Map(
    function(task, again) {
      saved <- read_batches(task$folder)
      data.frame(
        dataset = datasets,
        compared = vapply(
          datasets,
          function(dataset) compare_dataset(saved, again, dataset),
          ""
        )
      )
    },
    tasks,
    batches
  )
  per_method(tasks, compared)
}

## In words. One that failed can be saved again later, when it succeeded: then
## that one counts
compare_dataset <- function(saved, again, dataset) {
  has_it <- function(batch) dataset %in% batch$datasets$dataset
  saved <- Filter(has_it, saved)
  if (length(saved) == 0) {
    return("not saved")
  }
  again <- Filter(has_it, again)[[1]]
  if (!any(vapply(saved, repeat_succeeded, NA, dataset))) {
    error <- function(batch) {
      batch$datasets$error[batch$datasets$dataset == dataset]
    }
    before <- error(saved[[1]])
    now <- error(again)
    if (identical(before, now)) {
      return(the_same)
    }
    return(paste0(
      if (is.na(now)) {
        "it failed before: "
      } else {
        "it failed with another error: "
      },
      sub("\n.*", "", before)
    ))
  }
  found <- compare_again(saved, again, dataset)
  if (!is.null(found$measured)) {
    return(found$measured)
  }
  if (is.null(found$other)) {
    return(the_same)
  }
  paste0(the_same, ", but not in `other`: ", toString(found$other))
}

the_same <- "the same"


## ---- Telling and saving -----------------------------------------------------

tell_rerun <- function(again) {
  compared <- again$compared$compared
  # nolint start: object_usage_linter. In the message.
  same <- sum(startsWith(compared, the_same))
  not_saved <- sum(compared == "not saved")
  other <- length(compared) - same - not_saved
  # nolint end
  if (not_saved < length(compared)) {
    cli::cli_inform(
      "Compared with what is saved: {same} the same, {other} different and {not_saved} not saved. See {.code $compared}."
    )
  }
  warned <- unique(stats::na.omit(again$datasets$warning))
  if (length(warned) > 0) {
    cli::cli_warn(c(
      "{sum(!is.na(again$datasets$warning))} of these gave a warning, see {.code $datasets}. The first:",
      as_plain_text(warned[1])
    ))
  }
  if (length(again$errors) > 0) {
    first <- again$datasets$error[!is.na(again$datasets$error)][1]
    cli::cli_warn(c(
      "{length(again$errors)} of these failed, see {.code $errors}. The first:",
      as_plain_text(first)
    ))
  }
}

## In a folder of its own, and never in batches/
save_rerun <- function(opened, setting, again, save_results, save_data) {
  if (!save_results && !save_data) {
    return(invisible())
  }
  folder <- new_rerun_folder(in_project(
    opened$project,
    "reruns",
    opened$name
  ))
  if (save_results) {
    write_results(opened, again$results, file.path(folder, "results.csv"))
  }
  if (save_data) {
    data <- list(
      study = opened$name,
      setting = setting,
      master_seed = opened$seed,
      data = again$data
    )
    write_whole(file.path(folder, "data.rds"), function(partial) {
      saveRDS(data, partial)
    })
  }
  cli::cli_inform("Saved in {.file {folder}}.")
}

## Called after the time, with a number when there is one of this second
new_rerun_folder <- function(reruns, now = Sys.time()) {
  dir.create(reruns, recursive = TRUE, showWarnings = FALSE)
  folder <- file.path(reruns, format(now, "%Y-%m-%d_%H-%M-%S"))
  tries <- c(folder, paste0(folder, "_", 2:100))
  for (one in tries) {
    if (dir.create(one, showWarnings = FALSE)) {
      return(one)
    }
  }
  cli::cli_abort(
    "Could not make a folder in {.file {reruns}}.",
    call = called_function()
  )
}


## ---- Finding a task ---------------------------------------------------------

## The tasks of a row of the plan: one, or one per method. `method`: only that
## one
find_tasks <- function(opened, setting, method = NULL) {
  if (length(setting) != 1) {
    cli::cli_abort(
      "{.arg setting} must be the name of one setting.",
      call = called_function()
    )
  }
  tasks <- Filter(function(one) one$name == setting, opened$tasks)
  if (length(tasks) == 0) {
    cli::cli_abort(
      "{opened$name} has no setting {.val {setting}}.",
      call = called_function()
    )
  }
  if (is.null(method)) {
    return(tasks)
  }
  found <- Filter(
    function(one) identical(one$arguments[["method"]], method),
    tasks
  )
  if (length(found) == 0) {
    cli::cli_abort(
      "{setting} has no method {.val {method}}.",
      call = called_function()
    )
  }
  found
}

## The same, but one task: an error when the row has several and `method` does
## not say which
find_one_task <- function(opened, setting, method) {
  tasks <- find_tasks(opened, setting, method)
  if (length(tasks) > 1) {
    # nolint next: object_usage_linter. In the message.
    methods <- vapply(tasks, function(one) one$arguments$method, "")
    cli::cli_abort(
      "Give the {.arg method}: {.or {.val {methods}}}.",
      call = called_function()
    )
  }
  tasks[[1]]
}
