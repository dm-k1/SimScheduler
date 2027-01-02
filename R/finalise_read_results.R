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

## The results of these tasks of a study, also what failed: see
## results_of_task(). With a warning when some are not finished, or have
## datasets without results
results_of <- function(tasks) {
  short <- count_rows(Filter(
    function(task) length(datasets_missing(task, tasks)) > 0,
    tasks
  ))
  if (short > 0) {
    cli::cli_warn(
      "{short} task{?s} do{?es/} not have all {?its/their} datasets yet."
    )
  }
  each <- lapply(tasks, results_of_task, tasks, all = TRUE)
  empty <- without_rows(tasks, each)
  if (length(empty) > 0) {
    cli::cli_warn(empty_in_words(empty))
  }
  finalise_one_table(each)
}

## The results of several tasks, with the column `error` last
finalise_one_table <- function(each) {
  results <- dplyr::bind_rows(c(
    list(data.frame(error = character())),
    unname(each)
  ))
  results[c(setdiff(names(results), "error"), "error")]
}

## Per task the number of datasets that succeeded and gave no results, only
## where there are any. `results`: those of each task
without_rows <- function(tasks, results) {
  empty <- mapply(
    function(task, results) {
      length(setdiff(datasets_back(task, tasks), results$dataset))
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

has_result_files <- function(opened) file.exists(opened$results_file)

write_results <- function(opened, results, file = opened$results_file) {
  first <- c("setting", "dataset", names(for_results(opened$tasks[[1]]$row)))
  results <- results[union(intersect(first, names(results)), names(results))]
  results <- cbind(
    master_seed = rep(opened$seed, nrow(results)),
    results[!vapply(results, is.list, NA)]
  )
  write_whole(file, function(partial) {
    utils::write.csv(results, partial, row.names = FALSE, na = "")
  })
  file
}

## Says how many datasets failed, with any method, and what happens with them
tell_about_failed <- function(opened, results) {
  failed <- !is.na(results$error)
  many <- length(unique(paste(results$setting, results$dataset)[failed]))
  if (many == 0) {
    return(invisible())
  }
  cli::cli_inform(c(
    "{opened$name}: {many} dataset{?s} failed. In the results {?it is/they are} without numbers, and the column {.code error} says why.",
    i = if (!has_summary(opened)) {
      NULL
    } else if (drop_failed_from(opened$simulation$plan)) {
      "{.code summarise} does not get {cli::qty(many)}{?it/them}."
    } else {
      "{.code summarise} gets {cli::qty(many)}{?it/them} too. With {.code drop_failed = TRUE} in the plan or {.fn simulation} it does not."
    }
  ))
}
