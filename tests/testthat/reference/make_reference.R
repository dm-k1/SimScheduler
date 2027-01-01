## =====================================================================
##  Makes what test-reference.R compares every later version with. In this
##  folder, with SimScheduler installed:
##
##    Rscript make_reference.R <study>    such as fixed, or several
##
##  A new study: make a folder with its R file, and run this for it. The test
##  finds the folder by itself. Use a released version where you can, so that
##  the present one does not only agree with itself.
##
##  For a study that has a reference, only when results change on purpose. That
##  is a decision, with a line in NEWS that says so. So this never writes over
##  one: first delete expected/ of that study yourself.
## =====================================================================

source("../helper-reference.R")

new_study <- function(study, env = parent.frame()) {
  project <- withr::local_tempdir(.local_envir = env)
  reference_study(".", study, project)
}

make_reference <- function(study) {
  expected <- file.path(study, "expected")
  if (file.exists(expected)) {
    stop(study, " has a reference already. Read the top of this file.")
  }

  # from the start to the end
  file <- new_study(study)
  outcome <- reference_outcome(file, run_reference(file))

  # few datasets may fail
  few <- suppressWarnings(run_reference(
    new_study(study),
    max_failed_datasets = 1
  ))
  outcome$set_aside <- reference_set_aside(few)

  # only the first round. Without task.rds, which has the versions of R and the
  # packages of this computer
  file <- new_study(study)
  run_reference(file, "estimate")
  batches <- reference_batches(file)

  dir.create(expected)
  for (name in names(outcome)) {
    write_reference(outcome[[name]], file.path(expected, paste0(name, ".csv")))
  }
  saveRDS(batches, file.path(study, "batches.rds"))
  version <- as.character(packageVersion("SimScheduler"))
  writeLines(version, file.path(study, "made_with.txt"))
}

studies <- commandArgs(trailingOnly = TRUE)
unknown <- setdiff(studies, reference_studies("."))
if (length(studies) == 0 || length(unknown) > 0) {
  stop("Name one or more of: ", toString(reference_studies(".")))
}
for (study in studies) {
  make_reference(study)
}
