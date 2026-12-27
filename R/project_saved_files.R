## =====================================================================
##  The files in batches/: all that is saved of a study while it runs
##
##  <project>/batches/<study>/
##    asked_for.csv         how many datasets each task has been given so far, and for which
##                          target
##    <task>/task.rds       what cached() compares the code and arguments with
##    <task>/batch_001.rds  list(results, measured, datasets, master_seed, seeds_made_with):
##                          `measured` are the names of the columns to measure, `datasets` has per
##                          dataset its seed, seconds, error (NA: it succeeded) and warning
## =====================================================================

## ---- Batches -----------------------------------------------------------------------------

batch_file <- function(folder, number) file.path(folder, sprintf("batch_%03d.rds", number))

batch_files <- function(folder) list.files(folder, "^batch_[0-9]+[.]rds$", full.names = TRUE)

## The files of new batches: the smallest numbers that are not there, and not `promised` to a
## batch that is still to come
free_files <- function(folder, how_many, promised) {
  taken <- c(batch_files(folder), promised)
  utils::head(setdiff(batch_file(folder, seq_len(length(taken) + how_many)), taken), how_many)
}

save_batch <- function(batch, file) {
  if (file.exists(file)) {
    stop(file, " exists already: is another run using this study?")
  }
  write_whole(file, function(partial) saveRDS(batch, partial))
}

## One part of every batch of a task, such as its `datasets`: a list
from_batches <- function(folder, part) {
  lapply(batch_files(folder), function(file) readRDS(file)[[part]])
}

## One of a study's saved batches, for what they all share (NULL: there are none)
first_saved_batch <- function(folder) {
  files <- list.files(folder, "^batch_[0-9]+[.]rds$", recursive = TRUE, full.names = TRUE)
  if (length(files) > 0) readRDS(files[1])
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
