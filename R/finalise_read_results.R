## =====================================================================
##  The results of a study: every dataset that its tasks use, in one table and in its file
## =====================================================================

## The results of every task, with a warning when some are not finished
results_of <- function(opened) {
  short <- sum(vapply(
    opened$tasks,
    function(task) length(datasets_missing(task, opened$tasks)) > 0,
    NA
  ))
  if (short > 0) {
    warning(short, " tasks do not have all their datasets yet", call. = FALSE)
  }
  dplyr::bind_rows(lapply(opened$tasks, results_of_task, opened$tasks))
}

## The columns on how much to run stay out of it: they say nothing about a result
write_results <- function(opened, results) {
  first <- c("task", "dataset", names(for_results(opened$tasks[[1]]$row)))
  results <- results[setdiff(union(intersect(first, names(results)), names(results)), how_much)]
  results <- cbind(
    master_seed = rep(opened$seed, nrow(results)),
    results[!vapply(results, is.list, NA)]
  )
  write_whole(opened$results_file, function(partial) {
    utils::write.csv(results, partial, row.names = FALSE, na = "")
  })
  opened$results_file
}
