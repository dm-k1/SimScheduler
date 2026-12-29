## =====================================================================
##  Reading the files in batches/: all that is saved of a study while it runs
##
##  <project>/batches/<study>/
##    <task>/task.rds       what cached() compares the code and arguments with
##    <task>/batches.rds    every batch by its number: list(results, measured,
##                          datasets, master_seed, seeds_made_with). `measured`
##                          are the names of the columns to measure, `datasets`
##                          has per dataset its seed, seconds, error (NA: it
##                          succeeded) and warning
## =====================================================================

batches_file <- function(folder) file.path(folder, "batches.rds")

has_batches <- function(folder) file.exists(batches_file(folder))

## Every batch of a task: a list, by its number
read_batches <- function(folder) {
  if (has_batches(folder)) readRDS(batches_file(folder))
}

## One of a study's saved batches, for what they all share (NULL: there are
## none)
first_saved_batch <- function(folder) {
  files <- list.files(
    folder,
    "^batches[.]rds$",
    recursive = TRUE,
    full.names = TRUE
  )
  if (length(files) > 0) readRDS(files[1])[[1]]
}
