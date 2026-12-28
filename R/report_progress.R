## =====================================================================
##  How far is it? A manager: load_scheduler.R starts it during the run and at the end
## =====================================================================

## During the run: now and then a message, and a new progress table every few seconds. A table with
## every task takes a while to write, and some batches take no time
report_progress <- function(run) {
  if (difftime(Sys.time(), run$reported, units = "mins") > 10) {
    report(run)
    run$reported <- Sys.time()
  }
  if (is.null(run$written) || difftime(Sys.time(), run$written, units = "secs") > 5) {
    write_progress(run)
    run$written <- Sys.time()
  }
}

## At the end. Gives the progress table
report_end <- function(run) {
  write_progress(run)
  report(run)
  if (run$settings$only_first_round) {
    report_estimate(run)
  }
  progress_of(run)
}


## ---- The messages ------------------------------------------------------------------------

report <- function(run) {
  states <- vapply(run$status, `[[`, "", "state")
  message(sprintf(
    "%d of %d groups done, %d set aside. Core hours: %s spent, %s",
    sum(states == "done"),
    length(states),
    sum(startsWith(states, "set aside")),
    in_words(hours_spent(run)),
    expected_in_words(run, hours_expected(run))
  ))
}

## After an estimate: what each study still needs, how long the batches take, and what the numbers
## are worth
report_estimate <- function(run) {
  if (length(run$studies) > 1) {
    expected <- hours_expected(run)
    study <- vapply(run$tasks, `[[`, "", "study")
    for (name in unique(study)) {
      message("  ", name, ": ", expected_in_words(run, expected[study == name]))
    }
  }
  longest <- longest_batches(run)
  if (length(longest) > 0) {
    message(
      "The longest batches, if you want to change `batch` in the plan before the full run:\n",
      paste0("  ", longest, collapse = "\n")
    )
  }
  message(
    "This is an estimate: a group may need more once its next datasets are back. ",
    "What ran is kept for the full run."
  )
}

## The tasks that need more and have the longest batches, at most `most` of them: a line for each
longest_batches <- function(run, most = 5) {
  needs_more <- vapply(run$tasks, function(task) length(datasets_missing(task, run$tasks)) > 0, NA)
  each <- vapply(run$tasks[needs_more], seconds_per_dataset, 1)
  batch <- vapply(run$tasks[needs_more], `[[`, 1, "batch")
  first <- utils::head(order(each * batch, decreasing = TRUE, na.last = NA), most)
  sprintf(
    "%s: %s per dataset, so a batch of %.0f takes %s",
    names(each)[first],
    vapply(each[first], seconds_in_words, ""),
    batch[first],
    vapply((each * batch)[first], seconds_in_words, "")
  )
}


## ---- The progress table ------------------------------------------------------------------

progress_of <- function(run) {
  status <- run$status[vapply(run$tasks, `[[`, "", "group")]
  per_task <- function(value, type) unname(vapply(run$tasks, value, type))
  data.frame(
    study = per_task(function(task) task$study, ""),
    task = per_task(function(task) task$name, ""),
    method = per_task(
      function(task) if (is.na(task$row$methods)) NA_character_ else task$arguments$method,
      ""
    ),
    group = per_task(function(task) sub("^[^/]*/", "", task$group), ""),
    target_type = per_task(function(task) task$row$target_type, ""),
    status = unname(vapply(status, `[[`, "", "state")),
    asked_for = per_task(function(task) task$wanted, 1),
    still_needed = per_task(function(task) length(datasets_missing(task, run$tasks)), 1L),
    failed = per_task(function(task) length(failed_datasets(task)), 1L),
    warned = per_task(function(task) sum(!is.na(task$datasets$warning)), 1L),
    precision = unname(vapply(status, function(one) as.numeric(one$precision %||% NA), 1)),
    target = unname(vapply(status, function(one) as.numeric(one$target %||% NA), 1)),
    core_hours = per_task(function(task) in_hours(run, sum(task$datasets$seconds)), 1),
    core_hours_left = unname(hours_expected(run))
  )
}

write_progress <- function(run) {
  progress <- progress_of(run)
  for (study in run$studies) {
    write_whole(study$progress_file, function(partial) {
      utils::write.csv(progress[progress$study == study$name, ], partial, row.names = FALSE)
    })
  }
}


## ---- Time in words -----------------------------------------------------------------------

expected_in_words <- function(run, expected) {
  unknown <- sum(is.na(expected))
  hours <- sum(expected, na.rm = TRUE)
  paste0(
    in_words(hours, "about "),
    " more expected (",
    time_in_words(run, hours),
    ")",
    if (unknown > 0) paste0(", without ", unknown, " tasks of which none has run yet"),
    "."
  )
}

## Core hours as time on the clock, when no worker ever waits
time_in_words <- function(run, hours) {
  workers <- max(1, run$settings$workers)
  hours <- hours / (workers * run$cores_per_worker)
  paste0(in_words(hours), " hours on ", workers, if (workers == 1) " worker" else " workers")
}

in_words <- function(hours, about = "") {
  if (hours > 0 && hours < 0.05) "less than 0.1" else sprintf("%s%.1f", about, hours)
}

seconds_in_words <- function(seconds) {
  if (seconds < 1) {
    "less than a second"
  } else if (seconds < 100) {
    sprintf("about %.0f seconds", seconds)
  } else if (seconds < 100 * 60) {
    sprintf("about %.0f minutes", seconds / 60)
  } else {
    sprintf("about %.1f hours", seconds / 3600)
  }
}
