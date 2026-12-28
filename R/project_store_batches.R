## =====================================================================
##  The files in batches/: all that is saved of a study while it runs
##
##  <project>/batches/<study>/
##    asked_for.csv         how many datasets each task has been given so far, and for which
##                          target
##    <task>/task.rds       what cached() compares the code and arguments with
##    <task>/batches.rds    every batch by its number: list(results, measured, datasets,
##                          master_seed, seeds_made_with). `measured` are the names of the
##                          columns to measure, `datasets` has per dataset its seed, seconds,
##                          error (NA: it succeeded) and warning
##    <task>/batch_001.rds  one such batch, from an older version. They are read too
## =====================================================================

## ---- Batches -----------------------------------------------------------------------------

batches_file <- function(folder) file.path(folder, "batches.rds")

is_batch_file <- "^(batches|batch_[0-9]+)[.]rds$"

has_batches <- function(folder) length(list.files(folder, is_batch_file)) > 0

## Every batch of a task: a list, by its number
read_batches <- function(folder) {
  older <- list.files(folder, "^batch_[0-9]+[.]rds$", full.names = TRUE)
  batches <- lapply(older, readRDS)
  names(batches) <- as.integer(sub("^batch_([0-9]+)[.]rds$", "\\1", basename(older)))
  if (file.exists(batches_file(folder))) {
    batches <- c(batches, readRDS(batches_file(folder)))
  }
  by_number(batches)
}

by_number <- function(batches) batches[order(as.integer(names(batches)))]

## Adds batches, by their number, to those in the file
save_batches <- function(new, folder) {
  file <- batches_file(folder)
  batches <- c(if (file.exists(file)) readRDS(file), new)
  if (anyDuplicated(names(batches))) {
    stop(file, " has such a batch already: is another run using this study?")
  }
  write_whole(file, function(partial) saveRDS(by_number(batches), partial))
}

## One of a study's saved batches, for what they all share (NULL: there are none)
first_saved_batch <- function(folder) {
  files <- list.files(folder, is_batch_file, recursive = TRUE, full.names = TRUE)
  if (length(files) > 0) read_batches(dirname(files[1]))[[1]]
}


## ---- asked_for.csv -----------------------------------------------------------------------

## asked_for.csv as a table, without rows when there is none. A file from before the target
## was saved in it has NA there
read_asked_for <- function(folder) {
  file <- file.path(folder, "asked_for.csv")
  asked <- data.frame(
    task = character(),
    datasets = numeric(),
    target_type = character(),
    target = numeric()
  )
  if (file.exists(file)) {
    asked <- dplyr::bind_rows(
      asked,
      utils::read.csv(file, colClasses = c(task = "character", datasets = "numeric"))
    )
  }
  asked
}

## One file per study, so the tasks of a group get their datasets in one step. A
## run that stops halfway then knows which round it was in.
save_asked_for <- function(run, folder) {
  file <- file.path(folder, "asked_for.csv")
  tasks <- run$studies[[folder]]$tasks
  now <- data.frame(
    task = vapply(tasks, `[[`, "", "id"),
    datasets = vapply(run$tasks[names(tasks)], `[[`, 1, "round"),
    target_type = vapply(tasks, function(task) task$row$target_type, ""),
    target = vapply(tasks, function(task) as.numeric(task$row$target), 1)
  )
  # rows that are not in the plan now
  before <- read_asked_for(folder)
  now <- rbind(now, before[!before$task %in% now$task, ])
  write_whole(file, function(partial) utils::write.csv(now, partial, row.names = FALSE))
}


## ---- Writing any file --------------------------------------------------------------------

## Write under another name, then rename: a run that stops leaves no half files
write_whole <- function(file, write) {
  dir.create(dirname(file), recursive = TRUE, showWarnings = FALSE)
  partial <- tempfile(tmpdir = dirname(file), fileext = ".partial")
  write(partial)
  if (!file.rename(partial, file)) stop("Could not write ", file)
}
