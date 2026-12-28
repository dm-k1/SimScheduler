## =====================================================================
##  When the batches that are back are saved. Until then they are in `run$not_saved`. Before
##  anything is saved, this run must still have the lock on its studies
## =====================================================================

## A task has all its batches in one file, which is written again for each new one. That takes
## long when it is large and batches are short. So a batch is saved at once, unless the file was
## written just now: at most every 5 seconds, and never more than 5% of the time. A crash loses
## only what was still waiting; those datasets run again
save_what_is_due <- function(run) {
  for (folder in names(run$not_saved)) {
    last <- run$saved[[folder]]
    if (is.null(last) || difftime(Sys.time(), last$at, units = "secs") > max(5, 20 * last$took)) {
      save_waiting(run, folder)
    }
  }
}

save_waiting <- function(run, folder) {
  if (is.null(run$not_saved[[folder]])) {
    return(invisible())
  }
  keep_locks(run)
  started <- Sys.time()
  save_batches(run$not_saved[[folder]], folder)
  run$not_saved[[folder]] <- NULL
  run$saved[[folder]] <- list(
    at = Sys.time(),
    took = as.numeric(difftime(Sys.time(), started, units = "secs"))
  )
}

save_all <- function(run) {
  for (folder in names(run$not_saved)) {
    save_waiting(run, folder)
  }
}

keep_locks <- function(run) {
  for (file in names(run$locks)) {
    keep_lock(file, run$locks[[file]])
  }
}
