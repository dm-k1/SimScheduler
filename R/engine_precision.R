## =====================================================================
##  How precise are the results of a group, and how many datasets do they need?
## =====================================================================

## How precise a group is now: list(precision, target, needed)
measure <- function(run, tasks) {
  study <- run$studies[[tasks[[1]]$study_folder]]
  name <- tasks[[1]]$row$target_type
  target <- as.numeric(tasks[[1]]$row$target)
  results <- dplyr::bind_rows(lapply(tasks, results_of_task, run$tasks))
  own <- study$functions[[name]]
  now <- if (is.function(own)) {
    from_seed(group_seed(run$seed, study$name, tasks[[1]]$group), own(results, target))
  } else {
    mcse_of_means(results, target, unique(unlist(lapply(tasks, measured_columns))))
  }
  least_precise(now, name)
}

## The function in `target_type` gives a row per quantity with its precision (such as an MCSE),
## its target and the datasets it needs. Of these the one that is furthest from its target, with
## the largest number that is needed by one that is not there.
least_precise <- function(now, name) {
  numbers <- c("precision", "target", "needed")
  usable <- is.data.frame(now) &&
    nrow(now) > 0 &&
    all(numbers %in% names(now)) &&
    all(vapply(now[numbers], function(x) is.numeric(x) && all(is.finite(x)), NA)) &&
    all(now$target > 0)
  if (!usable) {
    stop(name, "() gave no usable precision, target and needed", call. = FALSE)
  }
  short <- now$precision > now$target
  worst <- which.max(now$precision / now$target)
  list(
    precision = now$precision[worst],
    target = now$target[worst],
    needed = if (any(short)) max(now$needed[short]) else 0
  )
}

## `target_type` mcse: of the mean of every numeric column in `measured`, apart for each task
## and each combination of the other columns, such as a method
mcse_of_means <- function(results, target, measured) {
  number <- vapply(results[measured], function(x) is.numeric(x) || is.logical(x), NA)
  if (!any(number)) {
    stop("`measured` has no column with numbers", call. = FALSE)
  }
  belongs_to <- unique(c("task", intersect("method", names(results)), measured[!number]))
  for (name in measured[number]) {
    if (!all(is.finite(results[[name]]))) {
      stop("`measured` has missing or infinite values in the column ", name, call. = FALSE)
    }
  }
  # a number for each combination; a missing label is one like any other
  numbered <- lapply(results[belongs_to], function(column) match(column, unique(column)))
  quantity <- do.call(paste, unname(numbered))
  if (anyDuplicated(data.frame(quantity, results$dataset))) {
    stop(
      "A dataset has several numbers for one mean: add a column to `measured` that says ",
      "what each belongs to",
      call. = FALSE
    )
  }
  dplyr::bind_rows(lapply(results[measured[number]], function(column) {
    each <- split(column, quantity)
    precision <- vapply(
      each,
      function(x) if (all(x %in% c(0, 1))) mcse_proportion(x) else stats::sd(x) / sqrt(length(x)),
      1
    )
    data.frame(
      precision,
      target,
      needed = datasets_needed(precision, target, lengths(each)),
      row.names = NULL
    )
  }))
}
