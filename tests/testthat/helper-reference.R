## The reference studies, and what came out of them. Also used by
## reference/make_reference.R, with an earlier version too: so only functions
## that SimScheduler exports
##
##   reference/before/   from an earlier released version: only the datasets
##                       that did not fail, and batches to go on with
##   reference/now/      from the present way to work: also what failed

reference_studies <- c("fixed", "means", "methods")

## Since then failed datasets are in the results
keeps_failed <- function() {
  "drop_failed" %in% names(formals(SimScheduler::simulation))
}

## A project with the reference studies: `from` is the folder reference/. With
## what the earlier version saved of the first round, if `saved`
reference_project <- function(from, project, saved = FALSE) {
  file.copy(file.path(from, "studies"), project, recursive = TRUE)
  if (saved) {
    batches <- readRDS(file.path(from, "before", "batches.rds"))
    for (file in names(batches)) {
      dir.create(dirname(file.path(project, file)), recursive = TRUE)
      saveRDS(batches[[file]], file.path(project, file))
    }
  }
  project
}

reference_files <- function(project) {
  files <- file.path(project, "studies", paste0(reference_studies, ".R"))
  stats::setNames(files, reference_studies)
}

run_reference <- function(project, mode = "full", max_failed = 20) {
  suppressMessages(SimScheduler::run_simulations(
    as.list(unname(reference_files(project))),
    mode = mode,
    seed = 2026,
    workers = 0,
    budget = 1,
    max_failed = max_failed
  ))
}

## What a run gives, as tables. The time that something took is not in it.
## `progress`: what run_simulations() returned
outcome_now <- function(project, progress) {
  force(progress) # the run itself, before its results are read
  files <- reference_files(project)
  results <- lapply(files, SimScheduler::read_results)
  outcome_of(project, progress, results, "failed")
}

## The same without the datasets that failed, as before there was `drop_failed`.
## The studies are not run again: only their tables are made with it
outcome_before <- function(project, progress) {
  force(progress)
  files <- reference_files(project)
  if (!keeps_failed()) {
    results <- lapply(files, SimScheduler::read_results)
    return(outcome_of(project, progress, results))
  }
  results <- lapply(files, SimScheduler::read_results, drop_failed = TRUE)
  for (file in files) {
    code <- readLines(file)
    begins <- which(code == "simulation(")
    writeLines(append(code, "  drop_failed = TRUE,", begins), file)
  }
  outcome_of(project, progress, results)
}

## `also`: other columns of `progress`
outcome_of <- function(project, progress, results, also = NULL) {
  decided <- c("study", "task", "method", "status", "asked_for", also)
  used <- lapply(results, function(one) split(one$dataset, one$task))
  with_summary <- reference_files(project)[c("means", "methods")]
  summaries <- lapply(with_summary, SimScheduler::summarise_results)
  names(results) <- paste0("results_", names(results))
  names(summaries) <- paste0("summary_", names(summaries))
  tables <- c(
    results,
    summaries,
    list(
      tasks = progress[c(decided, "precision", "target")],
      datasets = reference_datasets(project, do.call(c, unname(used)))
    )
  )
  lapply(tables, as.data.frame)
}

## Which tasks are set aside when few datasets may fail. How many had failed by
## then depends on how long each batch took, so that is not in it
outcome_aside <- function(progress) {
  progress <- as.data.frame(progress)
  progress$status <- sub(",.*", "", progress$status)
  progress[c("study", "task", "method", "status", "asked_for")]
}

## The seeds, errors and warnings of the datasets that a task uses, and of those
## that failed in between. What else ran depends on how long each batch took:
## datasets after the last one, and in earlier versions those that failed with
## another method. So that is not in it, and neither are the numbers of the
## batches. `used`: these datasets, by the name of the task
reference_datasets <- function(project, used) {
  root <- file.path(project, "batches")
  files <- sort(
    list.files(root, "^batches[.]rds$", recursive = TRUE),
    method = "radix"
  )
  rows <- lapply(files, function(file) {
    batches <- unname(readRDS(file.path(root, file)))
    datasets <- do.call(rbind, lapply(batches, `[[`, "datasets"))
    task <- strsplit(file, "/", fixed = TRUE)[[1]][2]
    counts <- datasets$dataset %in% used[[task]]
    failed <- !is.na(datasets$error) & datasets$dataset < max(used[[task]])
    datasets <- datasets[counts | failed, ]
    datasets <- datasets[order(datasets$dataset), ]
    columns <- c("dataset", "seed", "error", "warning")
    data.frame(task = dirname(file), datasets[columns], row.names = NULL)
  })
  do.call(rbind, rows)
}

## All digits, so that reading it back gives the same numbers
write_reference <- function(table, file) {
  numbers <- vapply(table, is.double, NA)
  table[numbers] <- lapply(table[numbers], sprintf, fmt = "%.17g")
  text <- which(!numbers & !vapply(table, is.integer, NA))
  utils::write.csv(table, file, row.names = FALSE, quote = text)
}

## With the kinds of columns that `like` has
read_reference <- function(file, like) {
  utils::read.csv(
    file,
    colClasses = vapply(like, function(column) class(column)[1], "")
  )
}
