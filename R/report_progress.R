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
  if (
    is.null(run$written) ||
      difftime(Sys.time(), run$written, units = "secs") > 5
  ) {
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
  } else {
    report_slowest(run)
  }
  progress_of(run)
}


## ---- The messages ------------------------------------------------------------------------

report <- function(run) {
  states <- vapply(run$status, `[[`, "", "state")
  # nolint next: object_usage_linter. In the message.
  aside <- startsWith(states, "set aside")
  # nolint next: object_usage_linter. In the message.
  count <- count_datasets(run)
  expected <- hours_expected(run)
  # nolint next: object_usage_linter. In the message.
  at_least <- if (may_need_more(run, expected)) "at least "
  cli::cli_inform(c(
    "{sum(states == 'done')} of {length(states)} groups done, {sum(aside)} set aside. Datasets: {count$back} of {at_least}{count$needed} back, {count$running} running.",
    " " = "Core hours: {hours_in_words(hours_spent(run))} spent, {expected_in_words(run, expected)}"
  ))
}

## The datasets that are needed so far, those of them that are back, and those at
## a worker. With `methods` a dataset counts once per method. A task that is set
## aside needs nothing more
count_datasets <- function(run) {
  tasks <- Filter(function(task) !is_aside(run, task), run$tasks)
  needed <- sum(vapply(tasks, `[[`, 1, "wanted"))
  missing <- lapply(tasks, datasets_missing, run$tasks)
  list(
    needed = needed,
    back = needed - sum(lengths(missing)),
    running = sum(vapply(
      run$running,
      function(batch) length(batch$work$datasets),
      1L
    ))
  )
}

## After an estimate: what each study still needs, how long the batches take, and what the numbers
## are worth
report_estimate <- function(run) {
  if (length(run$studies) > 1) {
    expected <- hours_expected(run)
    study <- vapply(run$tasks, `[[`, "", "study")
    for (name in unique(study)) {
      words <- expected_in_words(run, expected[study == name]) # nolint: object_usage_linter. In the message.
      cli::cli_inform(c(" " = "{name}: {words}"))
    }
  }
  longest <- longest_batches(run)
  if (length(longest) > 0) {
    cli::cli_inform(c(
      "The longest batches, if you want to change {.code batch} in the plan before the full run:",
      indented(as_plain_text(longest))
    ))
  }
  cli::cli_inform(
    "This is an estimate: a group may need more once its next datasets are back. What ran is kept for the full run."
  )
}

## After a smoke test and a full run. A dry run says nothing: see try_managers()
report_slowest <- function(run) {
  slowest <- slowest_tasks(run)
  if (length(slowest) > 0) {
    cli::cli_inform(c(
      "The slowest tasks:",
      indented(as_plain_text(slowest))
    ))
  }
}

## The tasks that take longest per dataset, at most `most` of them: a line for each. Not those that
## take less than a second
slowest_tasks <- function(run, most = 5) {
  each <- vapply(run$tasks, seconds_per_dataset, 1)
  each <- sort(each[which(each >= 1)], decreasing = TRUE)
  each <- utils::head(each, most)
  sprintf(
    "%s: %s per dataset",
    names(each),
    vapply(each, seconds_in_words, "")
  )
}

## The tasks that need more and have the longest batches, at most `most` of them: a line for each
longest_batches <- function(run, most = 5) {
  needs_more <- vapply(
    run$tasks,
    function(task) length(datasets_missing(task, run$tasks)) > 0,
    NA
  )
  each <- vapply(run$tasks[needs_more], seconds_per_dataset, 1)
  batch <- vapply(run$tasks[needs_more], `[[`, 1, "batch")
  first <- utils::head(
    order(each * batch, decreasing = TRUE, na.last = NA),
    most
  )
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
      function(task) {
        if (is.na(task$row$methods)) NA_character_ else task$arguments$method
      },
      ""
    ),
    group = per_task(function(task) sub("^[^/]*/", "", task$group), ""),
    target_type = per_task(function(task) task$row$target_type, ""),
    status = unname(vapply(status, `[[`, "", "state")),
    asked_for = per_task(function(task) task$wanted, 1),
    still_needed = per_task(
      function(task) length(datasets_missing(task, run$tasks)),
      1L
    ),
    failed = per_task(function(task) length(failed_datasets(task)), 1L),
    warned = per_task(function(task) sum(!is.na(task$datasets$warning)), 1L),
    precision = unname(vapply(
      status,
      function(one) as.numeric(one$precision %||% NA),
      1
    )),
    target = unname(vapply(
      status,
      function(one) as.numeric(one$target %||% NA),
      1
    )),
    seconds_per_dataset = per_task(seconds_per_dataset, 1),
    core_hours = per_task(
      function(task) in_hours(run, sum(task$datasets$seconds)),
      1
    ),
    core_hours_left = unname(hours_expected(run))
  )
}

write_progress <- function(run) {
  progress <- progress_of(run)
  for (opened in run$studies) {
    write_whole(opened$progress_file, function(partial) {
      utils::write.csv(
        progress[progress$study == opened$name, ],
        partial,
        row.names = FALSE
      )
    })
  }
}


## ---- What is still expected ----------------------------------------------------------------

## `expected`: the hours of some tasks, by their names, NA when none of its
## datasets is back
expected_in_words <- function(run, expected) {
  unknown <- sum(is.na(expected))
  hours <- sum(expected, na.rm = TRUE)
  more <- may_need_more(run, expected)
  if (unknown > 0 && hours < 0.05) {
    # "less than 0.1" would sound as if it were almost done
    has <- if (unknown == 1) "task has" else "tasks have"
    return(sprintf(
      "it is not known yet how many more, and %d %s nothing back.",
      unknown,
      has
    ))
  }
  at_least <- if (more && hours >= 0.05) "at least "
  clock <- time_in_words(hours, run$settings$workers, run$cores_per_worker)
  paste0(
    if (!is.null(at_least)) {
      sprintf("at least %.1f", hours)
    } else {
      hours_in_words(hours, "about ")
    },
    " more expected ",
    if (more && is.null(at_least)) "so far ",
    "(",
    if (!startsWith(clock, "less than")) at_least,
    clock,
    ")",
    if (unknown > 0) {
      sprintf(
        ", and %d %s not known yet",
        unknown,
        if (unknown == 1) "task" else "tasks"
      )
    },
    "."
  )
}

## Can it take longer than what is counted now? When a task has nothing back, or
## when a group is measured again and may then need another round
may_need_more <- function(run, expected) {
  not_ready <- vapply(
    run$tasks[names(expected)],
    function(task) {
      over <- run$status[[task$group]]$state == "done" || is_aside(run, task)
      task$target$measured && !over
    },
    NA
  )
  anyNA(expected) || any(not_ready)
}
