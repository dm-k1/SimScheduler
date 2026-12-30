## =====================================================================
##  One run at a time per study: a run that works on a study has a lock on it,
##  the file <project>/batches/<study>.running. How a lock works: see
##  tool_lock_file.R
## =====================================================================

lock_file <- function(study_file) {
  file.path(
    project_of(study_file),
    "batches",
    paste0(study_name(study_file), ".running")
  )
}

lock_study <- function(file) {
  take_lock(file, sub("[.]running$", "", basename(file)))
}

unlock_studies <- function(locks) {
  for (file in names(locks)) {
    release_lock(file, locks[[file]])
    # a study with a mistake leaves nothing behind
    if (length(list.files(dirname(file), all.files = TRUE, no.. = TRUE)) == 0) {
      unlink(dirname(file), recursive = TRUE)
    }
  }
}
