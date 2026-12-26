## =====================================================================
##  Does the code still belong to the saved batches?
## =====================================================================

## Before anything runs: stops if the code, condition, packages or `extra` of a task
## with saved batches changed, and leaves those batches as they are
check_code <- function(run, extra) {
  changed <- lapply(run$tasks, function(task) {
    functions <- run$studies[[dirname(task$folder)]]$functions
    tryCatch(
      check_task(
        functions[[task$condition$generate]],
        functions$analyse,
        task$condition,
        task$folder,
        extra
      ),
      cached_stop = function(e) e$changed %||% "task.rds cannot be read"
    )
  })
  changed <- Filter(Negate(is.null), changed)
  if (length(changed) == 0) {
    return(invisible())
  }
  stop(
    "Nothing was run: saved batches belong to other code or another condition.\n",
    paste0("  ", names(changed), ": ", vapply(changed, toString, ""), "\n"),
    "To run a task again, delete its folder in batches/. If the change cannot affect the\n",
    "results, delete only its task.rds, and the batches are kept.",
    call. = FALSE
  )
}

## cached() reads what the two functions call; this block itself computes nothing
check_task <- function(generate, analyse, condition, folder, extra) {
  withr::with_preserve_seed(suppressMessages(cached::cached(
    "task",
    {
      set.seed(1) # so the random state does not count
      generate
      analyse
      condition
    },
    extra = extra,
    dir = folder,
    on_change = "stop",
    rerun = length(batch_files(folder)) == 0
  )))
  NULL
}
