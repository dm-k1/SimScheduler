## =====================================================================
##  Doing chosen datasets, also ones that ran already: for rerun_datasets(), and
##  to see if a study still gives the same results. It is the line of steps of
##  load_scheduler.R without track, save and measure: the same configure makes
##  the batches and their seeds, and the same run hands them out.
##  Nothing is saved
## =====================================================================

## Writes down what was asked, in a small run of its own, so that the lists of
## the run that asks stay as they are. `tasks`: by their names. `asked`: the
## datasets per task, by the same names. `settings`: how to run, as those of a
## run. `pool`: workers that are there already. `full`: see run_batch()
partial_new <- function(
  tasks,
  asked,
  seed,
  settings,
  pool = NULL,
  full = FALSE
) {
  run <- new.env()
  run$seed <- seed
  # the sizes of a small copy are for all its datasets at once
  run$tasks <- lapply(tasks[names(asked)], function(task) {
    task$batch_sizes <- NULL
    task
  })
  # no budget, and no files in progress/ to wait for. Who asks wants to know
  # that a worker stopped, so a batch is not tried again
  run$settings <- utils::modifyList(
    settings,
    list(budget = Inf, report_minutes = Inf, max_lost = 1)
  )
  run$hours <- 0
  run$reported <- Sys.time()
  run$draws <- TRUE # no messages of its own: who asks says what happened
  run$pool <- pool
  run$full <- full
  initialise_lists(run)
  # in a whole run track writes this, and leaves out what is saved
  run$needed <- lapply(asked, function(datasets) {
    list(datasets = datasets, seconds = NA_real_, over = FALSE)
  })
  run$changed <- names(asked)
  run
}

## Until all is back. Gives per task a list with what run_batch() gives for each
## batch, or list(lost, batch) with the reason when its worker stopped.
## `meanwhile`: called after each time round
partial_run <- function(run, meanwhile = function() NULL) {
  results <- lapply(run$needed, function(needed) list())
  repeat {
    configure_batches(run)
    back <- run_batches(run)
    if (back$idle) {
      return(results)
    }
    if (!is.null(back$result)) {
      id <- back$batch$task
      results[[id]] <- c(results[[id]], list(back$result))
    } else if (!is.null(back$gave_up)) {
      id <- back$gave_up$task
      results[[id]] <- c(results[[id]], list(back$gave_up[c("lost", "batch")]))
    }
    meanwhile()
  }
}
