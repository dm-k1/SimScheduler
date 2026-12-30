## =====================================================================
##  Makes a reference: what the reference studies gave. test-reference.R
##  compares every later version with it. In this folder:
##
##    Rscript make_reference.R    with that version of SimScheduler installed
##
##  A version from before failed datasets were kept makes before/, and a later
##  one now/. The first is there so that the present version does not only agree
##  with itself: it stays of a released version.
##
##  Make one again only when results change on purpose. That is a decision, with
##  a line in NEWS that says so. So it never writes over a reference: first
##  delete that folder yourself.
## =====================================================================

source("../helper-reference.R")

version <- packageVersion("SimScheduler")
folder <- if (keeps_failed()) "now" else "before"
if (file.exists(folder)) {
  stop("There is a reference already. Read the top of this file.")
}
if (folder == "before" && length(unlist(version)) != 3) {
  stop("Not with ", version, ": before/ is made with a released version.")
}
dir.create(file.path(folder, "expected"), recursive = TRUE)
new_project <- function(env = parent.frame()) {
  reference_project(".", withr::local_tempdir(.local_envir = env))
}

## Saved batches to go on with: those of the first round, in one file, by the
## name of their own file. Without task.rds, which has the versions of R and the
## packages of this computer
save_batches_to_continue <- function() {
  project <- new_project()
  run_reference(project, "estimate")
  files <- list.files(
    file.path(project, "batches"),
    "^batches[.]rds$",
    recursive = TRUE
  )
  files <- file.path("batches", files)
  batches <- lapply(file.path(project, files), readRDS)
  names(batches) <- files
  saveRDS(batches, file.path(folder, "batches.rds"))
}

## From the start to the end
save_outcome <- function() {
  project <- new_project()
  progress <- run_reference(project)
  outcome <- if (keeps_failed()) {
    outcome_now(project, progress)
  } else {
    outcome_before(project, progress)
  }
  if (keeps_failed()) {
    few <- suppressWarnings(run_reference(new_project(), max_failed = 1))
    outcome$aside <- outcome_aside(few)
  }
  for (name in names(outcome)) {
    file <- file.path(folder, "expected", paste0(name, ".csv"))
    write_reference(outcome[[name]], file)
  }
}

if (folder == "before") {
  save_batches_to_continue()
}
save_outcome()
writeLines(as.character(version), file.path(folder, "made_with.txt"))
