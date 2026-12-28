## =====================================================================
##  One run at a time per study: a run that works on a study has a lock on it, the file
##  <project>/batches/<study>.running. How a lock works: see tool_lock_file.R
## =====================================================================

lock_file <- function(plan_file) {
  name <- sub("[.]csv$", "", basename(plan_file))
  file.path(dirname(dirname(plan_file)), "batches", paste0(name, ".running"))
}

lock_study <- function(file) take_lock(file, sub("[.]running$", "", basename(file)))

unlock_studies <- function(locks) {
  for (file in names(locks)) {
    release_lock(file, locks[[file]])
    # a plan with a mistake leaves nothing behind
    if (length(list.files(dirname(file), all.files = TRUE, no.. = TRUE)) == 0) {
      unlink(dirname(file), recursive = TRUE)
    }
  }
}

## Before anything is saved: an error when another run has one of the studies now
check_locks <- function(locks) {
  for (file in names(locks)) {
    if (!keep_lock(file, locks[[file]])) {
      stop(
        "This run stops, because another one has taken over: ",
        file,
        " has changed",
        call. = FALSE
      )
    }
  }
}
