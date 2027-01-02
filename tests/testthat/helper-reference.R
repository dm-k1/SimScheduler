## The reference studies, and what came out of them. Also used by
## reference/make_reference.R, with an earlier version too: so only functions
## that SimScheduler exports. Each study has a folder in reference/:
##
##   <study>.R       the study
##   expected/       what it gave, as tables
##   batches.rds     what was saved of it after the first round, to go on with
##   made_with.txt   the version of SimScheduler that made these two

## `from`: the folder reference/
reference_studies <- function(from) {
  sort(basename(list.dirs(from, recursive = FALSE)), method = "radix")
}

## The file of the study, in a project of its own. With what was saved of its
## first round, if `saved`
reference_study <- function(from, study, project, saved = FALSE) {
  dir.create(file.path(project, "studies"))
  file <- paste0(study, ".R")
  file.copy(file.path(from, study, file), file.path(project, "studies"))
  if (saved) {
    batches <- readRDS(file.path(from, study, "batches.rds"))
    for (name in names(batches)) {
      dir.create(dirname(file.path(project, name)), recursive = TRUE)
      saveRDS(batches[[name]], file.path(project, name))
    }
  }
  file.path(project, "studies", file)
}

run_reference <- function(
  file,
  mode = "full",
  max_failed_datasets = 20,
  workers = 0
) {
  suppressMessages(SimScheduler::run_simulations(
    file,
    mode = mode,
    seed = 2026,
    workers = workers,
    budget = 1,
    max_failed_datasets = max_failed_datasets
  ))
}

## What a run gives, as tables. The time that something took is not in it.
## `progress`: what run_simulations() returned
reference_outcome <- function(file, progress) {
  force(progress) # the run itself, before its results are read
  results <- SimScheduler::read_results(file)
  decided <- c("setting", "method", "status", "asked_for", "failed")
  tables <- list(
    results = results,
    tasks = progress[c(decided, "precision", "target")],
    datasets = reference_datasets(file, split(results$dataset, results$setting))
  )
  if (any(grepl("summarise =", readLines(file), fixed = TRUE))) {
    tables$summary <- SimScheduler::summarise_results(file)
  }
  lapply(tables, as.data.frame)
}

## Which tasks are set aside when few datasets may fail. The message is not in
## it, and neither is how many had failed by then: that depends on how long each
## batch took
reference_set_aside <- function(progress) {
  data.frame(
    setting = progress$setting,
    method = progress$method,
    set_aside = startsWith(progress$status, "set aside")
  )
}

## What is saved in batches/, by the name of the file in the project
reference_batches <- function(file) {
  project <- dirname(dirname(file))
  names <- list.files(
    file.path(project, "batches"),
    "^batches[.]rds$",
    recursive = TRUE
  )
  names <- file.path("batches", sort(names, method = "radix"))
  stats::setNames(lapply(file.path(project, names), readRDS), names)
}

## The seeds, errors and warnings of the datasets that a task uses, and of those
## that failed in between. What else ran depends on how long each batch took:
## datasets after the last one. So that is not in it, and neither are the
## numbers of the batches. `used`: these datasets, by the name of the task
reference_datasets <- function(file, used) {
  saved <- reference_batches(file)
  rows <- lapply(names(saved), function(name) {
    datasets <- do.call(rbind, lapply(unname(saved[[name]]), `[[`, "datasets"))
    # batches/<study>/<task>/, and then the method if there is one
    parts <- strsplit(dirname(name), "/", fixed = TRUE)[[1]]
    counts <- datasets$dataset %in% used[[parts[3]]]
    failed <- !is.na(datasets$error) &
      datasets$dataset < max(used[[parts[3]]])
    datasets <- datasets[counts | failed, ]
    datasets <- datasets[order(datasets$dataset), ]
    columns <- c("dataset", "seed", "error", "warning")
    data.frame(
      setting = parts[3],
      method = parts[4],
      datasets[columns],
      row.names = NULL
    )
  })
  do.call(rbind, rows)
}

## All digits, so that reading it back gives the same numbers
write_reference <- function(table, file) {
  numbers <- vapply(table, is.double, NA)
  table[numbers] <- lapply(table[numbers], sprintf, fmt = "%.17g")
  text <- which(vapply(table, is.character, NA) & !numbers)
  utils::write.csv(table, file, row.names = FALSE, quote = text)
}

## With the kinds of columns that `like` has
read_reference <- function(file, like) {
  utils::read.csv(
    file,
    colClasses = vapply(like, function(column) class(column)[1], "")
  )
}
