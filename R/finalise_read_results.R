## =====================================================================
##  The results of a study: every dataset that its tasks use, in one table and
##  in its file
## =====================================================================

## Those of a study that is read, with a warning when its code has changed
results_so_far <- function(opened) {
  tasks <- tasks_so_far(opened)
  warn_about_old_code(opened)
  results_of(tasks)
}

## The results of these tasks of a study, with a warning when some are not
## finished, or have datasets without results
results_of <- function(tasks) {
  short <- sum(vapply(
    tasks,
    function(task) length(datasets_missing(task, tasks)) > 0,
    NA
  ))
  if (short > 0) {
    cli::cli_warn(
      "{short} task{?s} do{?es/} not have all {?its/their} datasets yet."
    )
  }
  each <- lapply(tasks, results_of_task, tasks)
  empty <- without_rows(tasks, each)
  if (length(empty) > 0) {
    cli::cli_warn(empty_in_words(empty))
  }
  dplyr::bind_rows(each)
}

## Per task the number of datasets that succeeded and gave no results, only
## where there are any. `results`: those of each task
without_rows <- function(tasks, results) {
  empty <- mapply(
    function(task, results) {
      back <- intersect(datasets_used(task, tasks), task$datasets$dataset)
      length(setdiff(back, results$dataset))
    },
    tasks,
    results
  )
  empty[empty > 0]
}

empty_in_words <- function(empty) {
  lines <- as_plain_text(paste0(names(empty), ": ", empty))
  c(
    "{sum(empty)} dataset{?s} gave no rows in {.code measured}, so the results do not have {cli::qty(sum(empty))}{?it/them}.",
    stats::setNames(lines, rep("*", length(lines)))
  )
}

## Those of a study in the run
results_in_run <- function(run, opened) {
  results_of(run$tasks[names(opened$tasks)])
}

results_folder <- function(opened) dirname(dirname(opened$results_file))

has_result_files <- function(opened) file.exists(opened$results_file)

## Which tasks were measured together says nothing about a result, so it stays
## out of it
write_results <- function(opened, results) {
  first <- c("task", "dataset", names(for_results(opened$tasks[[1]]$row)))
  results <- results[setdiff(
    union(intersect(first, names(results)), names(results)),
    "measured_together"
  )]
  results <- cbind(
    master_seed = rep(opened$seed, nrow(results)),
    results[!vapply(results, is.list, NA)]
  )
  write_whole(opened$results_file, function(partial) {
    utils::write.csv(results, partial, row.names = FALSE, na = "")
  })
  opened$results_file
}
