## =====================================================================
##  Does the code still belong to the saved batches?
## =====================================================================

## Before anything runs: stops if the code, arguments, packages or `stop_if_changed` of a
## task with saved batches changed, and leaves those batches as they are. If
## nothing did, the code of tasks that are new is saved, to compare with later
check_code <- function(run, extra, ignored = NULL) {
  compared <- compare_tasks(run$tasks, extra)
  changed <- lapply(compared$changed, setdiff, ignored)
  if (any(lengths(changed) > 0)) {
    folders <- vapply(run$tasks[lengths(changed) > 0], `[[`, "", "study_folder")
    older <- Filter(has_result_files, run$studies[unique(folders)])
    # nolint next: object_usage_linter. In the message.
    results <- vapply(older, `[[`, "", "results_folder")
    cli::cli_abort(
      c(
        "Nothing was run: saved batches belong to other code or arguments.",
        changes_in_words(changed),
        compared$notes,
        i = "To run a task again, delete its folder in {.file batches/}.",
        i = "If the change cannot affect the results, name it in {.arg ignore_changed_code}, and the batches are kept.",
        if (length(results) > 0) {
          c(i = "The files in {.file {results}} are of the old code.")
        }
      ),
      call = called_function()
    )
  }
  ignore_changes(run$tasks, compared$changed, extra)
  for (task in run$tasks) {
    if (!has_batches(task$folder) || !has_code(task$folder)) {
      save_code(task, extra, rerun = TRUE)
    }
  }
}

## The saved batches of these tasks count as made with the code there is now.
## cached() keeps in task.rds what was ignored, and when
ignore_changes <- function(tasks, changed, extra) {
  changed <- changed[lengths(changed) > 0]
  for (name in names(changed)) {
    keep <- changed[[name]]
    keep[keep == "stop_if_changed"] <- "extra"
    save_code(tasks[[name]], extra, keep = keep)
  }
  if (length(changed) > 0) {
    cli::cli_inform(c(
      "Ignored, so the saved batches are kept:",
      changes_in_words(changed)
    ))
  }
}

## For results that are only read. The study says nothing about
## `stop_if_changed`, an argument of run_simulations(), so that is not compared
warn_about_old_code <- function(opened) {
  compared <- compare_tasks(opened$tasks)
  changed <- lapply(compared$changed, setdiff, "stop_if_changed")
  if (any(lengths(changed) > 0)) {
    cli::cli_warn(c(
      "{opened$name}: these results are of other code or arguments than the study has now.",
      changes_in_words(changed),
      compared$notes
    ))
  }
}

## list(changed, notes). `changed`: what_changed() of each task. `notes`: what
## cached says about it, such as that a new version of rlang can be the reason.
## It says so for every task, and here each note is there once, for a message of
## cli
compare_tasks <- function(tasks, extra = NULL) {
  withr::local_options(cli.condition_width = Inf, cli.num_colors = 1L)
  notes <- character()
  # each begins with the sign of a hint
  changed <- withCallingHandlers(
    lapply(tasks, what_changed, extra),
    message = function(m) {
      notes <<- union(notes, sub("^\\S ", "", condition_text(m)))
      tryInvokeRestart("muffleMessage")
    }
  )
  notes <- stats::setNames(as_plain_text(notes), rep("i", length(notes)))
  list(changed = changed, notes = notes)
}

## Text with what changed since the first batch of a task was saved. It is empty
## when nothing did, without batches, and without task.rds: that is deleted when
## a change does not matter
what_changed <- function(task, extra = NULL) {
  if (!has_batches(task$folder) || !has_code(task$folder)) {
    return(character())
  }
  changed <- compare_with_saved(
    cached::cached_changed,
    task$fns,
    task$arguments,
    task$folder,
    extra
  )
  if (identical(changed, "the saved file cannot be read")) {
    changed <- "task.rds cannot be read"
  }
  # cached() calls it after its own argument
  changed[changed == "extra"] <- "stop_if_changed"
  changed
}

has_code <- function(folder) file.exists(file.path(folder, "task.rds"))

## `...`: for cached(), what to do with code that is saved already
save_code <- function(task, extra, ...) {
  withr::with_preserve_seed(suppressMessages(compare_with_saved(
    cached::cached,
    task$fns,
    task$arguments,
    task$folder,
    extra,
    ...
  )))
  invisible()
}

## `extra`: `stop_if_changed` of run_simulations().
## `with`: cached() to save the code, cached_changed() to compare with it. They
## read what the functions call; the block itself computes nothing. When it
## changes, what is saved of every study is no longer accepted. Only what is in
## the study's file counts, and not the global variables of this session
compare_with_saved <- function(with, fns, arguments, folder, extra, ...) {
  generate <- fns$generate
  analyse <- fns$analyse
  method <- fns$method
  # only when there is any, so that other saved batches stay as they are
  assigned <- fns$assigned
  if (length(assigned) > 0) {
    names(assigned) <- paste0("analyse: ", names(assigned))
    arguments <- c(arguments, assigned)
  }
  without_globals(
    fns,
    with(
      "task",
      {
        set.seed(1) # so the random state does not count
        list(generate, analyse, method)
        arguments
      },
      extra = extra,
      dir = folder,
      ...
    )
  )
}

## A line per task that changed, for a message of cli
changes_in_words <- function(changed) {
  changed <- changed[lengths(changed) > 0]
  lines <- paste0(names(changed), ": ", vapply(changed, toString, ""))
  stats::setNames(as_plain_text(lines), rep("*", length(lines)))
}
