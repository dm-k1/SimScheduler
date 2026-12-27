## =====================================================================
##  Mode "estimate": a run that does not go beyond the first round of each task, and then says
##  what is still needed. The queue asks here what may run now; in every other mode that is
##  all that is lacking
## =====================================================================

estimating <- function(run) identical(run$settings$mode, "estimate")

## The datasets a task lacks and that may run. For an estimate only those of its first round
## (with a fixed number of datasets: one batch), however many it was asked for
to_run_now <- function(task, run) {
  if (estimating(run)) {
    task$wanted <- min(task$wanted, first_round_of(task$row))
  }
  datasets_missing(task, run$tasks)
}

first_round_of <- function(row) {
  if (row$target_type == "count") min(row$batch, row$target) else row$first
}

## What this run itself still costs, for its budget
hours_to_run_now <- function(run, ids = names(run$tasks)) {
  hours_expected(run, ids, function(task) to_run_now(task, run))
}

## For an estimate of a run that stopped in a later round: how precise what is there is. Not
## when it was measured just now
precision_so_far <- function(run, group, tasks) {
  if (!is.null(run$status[[group]]$precision) || tasks[[1]]$row$target_type == "count") {
    return(invisible())
  }
  now <- tryCatch(measure(run, tasks), error = function(e) NULL)
  run$status[[group]][c("precision", "target")] <- now[c("precision", "target")]
}

## After an estimate: what each study still needs, and what that number is worth
report_estimate <- function(run) {
  if (length(run$studies) > 1) {
    expected <- hours_expected(run)
    study <- vapply(run$tasks, `[[`, "", "study")
    for (name in unique(study)) {
      message("  ", name, ": ", expected_in_words(run, expected[study == name]))
    }
  }
  message(
    "This is an estimate: a group may need more once its next datasets are back. ",
    "What ran is kept for the full run."
  )
}
