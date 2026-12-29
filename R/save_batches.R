## =====================================================================
##  Save now, or wait? A manager: load_scheduler.R starts it with what is back.
##  It has the batches that wait to be saved, in `run$to_save`. Before anything
##  is saved, this run must still have the lock on its studies
## =====================================================================

## `results`: what create_batches() gives. Gives per task the datasets that are
## saved now
save_batches <- function(run, results) {
  check_locks(run$locks)
  if (!is.null(results$result)) {
    batch <- results$batch
    run$to_save[[batch$task]][[as.character(batch$number)]] <-
      c(
        results$result,
        master_seed = run$seed,
        seeds_made_with = seeds_made_with
      )
  }
  now <- Filter(
    function(id) save_now(run, id, results$on_their_way),
    names(run$to_save)
  )
  sapply(now, save_waiting, run = run, simplify = FALSE)
}

## A task has all its batches in one file, which is written again each time.
## That takes long when it is large and batches are short. So a batch waits,
## unless one of these is true. A crash loses only what was still waiting; those
## datasets run again
save_now <- function(run, id, on_their_way) {
  # nothing else of this round is on its way, so the task can go on
  !id %in% on_their_way ||
    # a dataset failed, and the task may have to stop
    has_failed(run$to_save[[id]]) ||
    # the file was not written for a while
    not_written_lately(run$saved[[id]])
}

has_failed <- function(batches) {
  any(vapply(batches, function(batch) any(!is.na(batch$datasets$error)), NA))
}

## At most every 5 seconds, and never more than 5% of the time. `last`: list(at,
## took)
not_written_lately <- function(last) {
  is.null(last) ||
    difftime(Sys.time(), last$at, units = "secs") > max(5, 20 * last$took)
}

save_waiting <- function(id, run) {
  started <- Sys.time()
  batches <- run$to_save[[id]]
  store_batches(batches, run$tasks[[id]]$folder)
  run$to_save[[id]] <- NULL
  took <- as.numeric(difftime(Sys.time(), started, units = "secs"))
  run$saved[[id]] <- list(at = Sys.time(), took = took)
  dplyr::bind_rows(unname(lapply(batches, `[[`, "datasets")))
}

## At the end, also after an error
save_all <- function(run) {
  if (length(run$to_save) > 0) {
    save_batches(run, list())
  }
}

## Before anything is saved: an error when another run has one of the studies
## now
check_locks <- function(locks) {
  for (file in names(locks)) {
    if (!keep_lock(file, locks[[file]])) {
      cli::cli_abort(
        "This run stops, because another one has taken over: {.file {file}} has changed.",
        call = called_function()
      )
    }
  }
}
