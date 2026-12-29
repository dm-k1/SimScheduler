## =====================================================================
##  Does the code still belong to the saved batches?
## =====================================================================

## Before anything runs: stops if the code, arguments, packages or `extra` of a task
## with saved batches changed, and leaves those batches as they are
check_code <- function(run, extra) {
  changed <- lapply(run$tasks, function(task) {
    tryCatch(
      check_task(task$fns, task$arguments, task$folder, extra),
      cached_stop = function(e) e$changed %||% "task.rds cannot be read"
    )
  })
  changed <- Filter(Negate(is.null), changed)
  if (length(changed) == 0) {
    return(invisible())
  }
  lines <- paste0(names(changed), ": ", vapply(changed, toString, ""))
  names(lines) <- rep("*", length(lines))
  cli::cli_abort(
    c(
      "Nothing was run: saved batches belong to other code or arguments.",
      as_plain_text(lines),
      i = "To run a task again, delete its folder in {.file batches/}.",
      i = "If the change cannot affect the results, delete only its {.file task.rds}, and the batches are kept."
    ),
    call = called_function()
  )
}

## cached() reads what the functions call; this block itself computes nothing
check_task <- function(fns, arguments, folder, extra) {
  generate <- fns$generate
  analyse <- fns$analyse
  method <- fns$method
  withr::with_preserve_seed(suppressMessages(cached::cached(
    "task",
    {
      set.seed(1) # so the random state does not count
      list(generate, analyse, method)
      arguments
    },
    extra = extra,
    dir = folder,
    on_change = "stop",
    rerun = !has_batches(folder)
  )))
  NULL
}
