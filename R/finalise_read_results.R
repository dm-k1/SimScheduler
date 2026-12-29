## =====================================================================
##  The results of a study: every dataset that its tasks use, in one table and in its file
## =====================================================================

## The results of these tasks of a study, with a warning when some are not finished
results_of <- function(tasks) {
  short <- sum(vapply(
    tasks,
    function(task) length(datasets_missing(task, tasks)) > 0,
    NA
  ))
  if (short > 0) {
    warning(short, " tasks do not have all their datasets yet", call. = FALSE)
  }
  dplyr::bind_rows(lapply(tasks, results_of_task, tasks))
}

## Those of a study in the run
results_in_run <- function(run, opened) {
  results_of(run$tasks[names(opened$tasks)])
}

## Which tasks were measured together says nothing about a result, so it stays out of it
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
