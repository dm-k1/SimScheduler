## =====================================================================
##  Does the code still belong to the saved batches?
## =====================================================================

## Before anything runs: stops if the code, arguments, packages or `extra` of a task
## with saved batches changed, and leaves those batches as they are
check_code <- function(run, extra) {
  changed <- lapply(run$tasks, function(task) {
    tryCatch(
      check_task(task$fn, task$arguments, task$folder, extra),
      cached_stop = function(e) e$changed %||% "task.rds cannot be read"
    )
  })
  changed <- Filter(Negate(is.null), changed)
  if (length(changed) == 0) {
    return(invisible())
  }
  stop(
    "Nothing was run: saved batches belong to other code or arguments.\n",
    paste0("  ", names(changed), ": ", vapply(changed, toString, ""), "\n"),
    "To run a task again, delete its folder in batches/. If the change cannot affect the\n",
    "results, delete only its task.rds, and the batches are kept.",
    call. = FALSE
  )
}

## cached() reads what the function calls; this block itself computes nothing
check_task <- function(fn, arguments, folder, extra) {
  withr::with_preserve_seed(suppressMessages(cached::cached(
    "task",
    {
      set.seed(1) # so the random state does not count
      fn
      arguments
    },
    extra = extra,
    dir = folder,
    on_change = "stop",
    rerun = length(batch_files(folder)) == 0
  )))
  NULL
}
