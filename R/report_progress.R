## =====================================================================
##  How far is it? A step: load_scheduler.R starts it during the run and at
##  the end
## =====================================================================

## Before anything is read or run, so that who watches sees that it began
report_start <- function(run) {
  run$state <- "starting"
  run$events <- list()
  for (opened in run$studies) {
    unlink(log_file(opened))
  }
  write_run(run)
  run$state <- "running"
}

## What the run does now, in one line. Not on the dashboard, which shows it itself
report_step <- function(run, text) {
  if (!isTRUE(run$draws)) {
    cli::cli_inform("{text}")
  }
}

## Once, when the first batch starts. After it there is only a line when
## something happened to a task: see tell()
report_running <- function(run) {
  if (isTRUE(run$told_running)) {
    return(invisible())
  }
  run$told_running <- TRUE
  over <- vapply(names(run$groups), function(group) is_over(run, group), NA)
  workers <- run$settings$workers
  text <- sprintf(
    "Running %s %s",
    counted(sum(!over), "task"),
    if (workers == 0) {
      "in this session"
    } else {
      paste("on", counted(workers, "worker"))
    }
  )
  # a small copy is not in the project folder
  if (!isTRUE(run$settings$small)) {
    text <- paste0(text, ". To see how far it is: watch_progress()")
  }
  report_step(run, text)
}

counted <- function(number, what) {
  sprintf("%.0f %s%s", number, what, if (number == 1) "" else "s")
}

## During the run: new files in progress/ every few seconds. A table with every
## task takes a while to write, and some batches take no time
report_progress <- function(run) {
  if (is.null(run$written) || seconds_since(run$written) >= seconds_per_write) {
    write_progress(run)
    draw_live(run)
    # after it: when writing takes long, it is not done more often
    run$written <- Sys.time()
  }
}

seconds_per_write <- 5

seconds_since <- function(time) {
  as.numeric(difftime(Sys.time(), time, units = "secs"))
}

## At the end. Gives the progress table
report_end <- function(run) {
  run$state <- if (run$over_budget) "over the budget" else "finished"
  write_progress(run)
  progress_of(run)
}

## After the results are written
report_finished <- function(run) {
  report_last(run)
  if (run$settings$only_first_round) {
    report_estimate(run)
  } else {
    report_slowest(run)
  }
}

## Also after an error, or Ctrl+C: then who watches sees that it is over
report_stopped <- function(run) {
  if (run$state %in% c("starting", "running")) {
    run$state <- "stopped"
    write_run(run)
    if (isTRUE(run$interrupted)) {
      cli::cli_inform(
        "Stopped after {as_clock(seconds_since(run$started))}. What was back is saved: start it again to go on."
      )
    }
  }
}


## ---- The messages -----------------------------------------------------------

## Something that happened to a task: a line in the messages, and one for who
## watches. `name`: <study>/<task>, and also the method when it is about one.
## `kind`: "done", "needs", "failed", "set aside" or "lost". `count` and `note`:
## the same as `text` but short, for who watches: 5, "datasets more". `about`:
## the name that the dashboard gives it
tell <- function(run, name, kind, text, note, count = NA, about = name) {
  now <- Sys.time()
  # the dashboard shows it too
  if (!isTRUE(run$draws)) {
    cli::cli_inform("{format(now, '%H:%M:%S')} {name}: {text}")
  }
  event <- list(
    at = now,
    study = sub("/.*", "", about),
    setting = sub("^[^/]*/", "", about),
    kind = kind,
    count = count,
    note = note
  )
  run$events <- c(run$events, list(event))
}

## The last one, with what is still needed
report_last <- function(run) {
  states <- vapply(run$status, `[[`, "", "state")
  # nolint next: object_usage_linter. In the message.
  aside <- startsWith(states, "set aside")
  # nolint next: object_usage_linter. In the message.
  count <- count_datasets(run)
  expected <- hours_expected(run)
  # nolint next: object_usage_linter. In the message.
  at_least <- if (may_need_more(run, expected)) "at least "
  still <- if (needs_nothing(run, expected)) {
    "nothing more is needed."
  } else {
    expected_in_words(run, expected)
  }
  # nolint next: object_usage_linter. In the message.
  after <- if (run$settings$only_first_round) {
    paste("The full run after this:", still)
  } else if (needs_nothing(run, expected)) {
    "Nothing more is needed."
  } else {
    paste("Time left:", still)
  }
  # nolint next: object_usage_linter. In the message.
  spent <- spent_in_words(run)
  # nolint next: object_usage_linter. In the message.
  ended <- if (run$over_budget) "Stopped" else "Finished"
  cli::cli_inform(c(
    "{format(Sys.time(), '%H:%M:%S')} {ended} after {as_clock(seconds_since(run$started))}. {sum(states == 'done')} of {length(states)} tasks done, {sum(aside)} set aside. Datasets: {count$back} of {at_least}{count$needed}.",
    " " = "{after}{spent}"
  ))
}

## The datasets that are needed so far, and those of them that are back. With
## `methods` a dataset counts once per method. A task that is set aside needs
## nothing more
count_datasets <- function(run) {
  tasks <- Filter(function(task) !is_aside(run, task), run$tasks)
  wanted <- sum(vapply(tasks, `[[`, 1, "wanted"))
  short <- function(task) datasets_short(task, run$tasks)
  list(needed = wanted, back = wanted - sum(vapply(tasks, short, 1)))
}

## Not when a dataset only took no time by the clock
needs_nothing <- function(run, expected) {
  !anyNA(expected) && sum(expected) == 0 && !may_need_more(run, expected)
}

## After an estimate: what each study still needs, how long the batches take,
## and what the numbers are worth
report_estimate <- function(run) {
  if (length(run$studies) > 1) {
    expected <- hours_expected(run)
    study <- vapply(run$tasks, `[[`, "", "study")
    for (name in unique(study)) {
      # nolint next: object_usage_linter. In the message.
      words <- expected_in_words(run, expected[study == name])
      cli::cli_inform(c(" " = "{name}: {words}"))
    }
  }
  longest <- longest_batches(run)
  if (length(longest) > 0) {
    cli::cli_inform(c(
      "The longest batches, if you want to change {.code batch} before the full run:",
      indented(as_plain_text(longest))
    ))
  }
  cli::cli_inform(
    "This is an estimate: a task may need more once its next datasets are back. What ran is kept for the full run."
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

## The tasks that take longest per dataset, at most `most` of them: a line for
## each. Not those that take less than a second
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

## The tasks that need more and have the longest batches, at most `most` of
## them: a line for each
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


## ---- What is still expected -------------------------------------------------

## `left`: what time_left() gives, or the same from the file of a run. The same
## words in the messages and for who watches
left_in_words <- function(left) {
  if (is.na(left$seconds)) {
    return(sprintf("Time left: not known yet (%s).", not_timed(left$not_timed)))
  }
  sprintf(
    "Time left: %s %s.",
    if (left$at_least) "at least" else "about",
    as_clock(left$seconds)
  )
}

after_in_words <- function(left) {
  if (is.na(left$after)) {
    return(sprintf(
      "The full run after this: not known yet (%d %s not measured).",
      left$not_measured,
      if (left$not_measured == 1) "task" else "tasks"
    ))
  }
  sprintf(
    "The full run after this: %s %s.",
    if (left$after_at_least) "at least" else "about",
    as_clock(left$after)
  )
}

not_timed <- function(tasks) {
  sprintf("%d %s not timed", tasks, if (tasks == 1) "task" else "tasks")
}

## With 0 workers the batches run in the session itself
workers_in_words <- function(busy, workers) {
  if (workers == 0) {
    "No workers: one batch at a time."
  } else {
    sprintf("%.0f of %.0f workers busy.", busy, workers)
  }
}

## Core hours are there for who gave a budget, or wants to choose one
hours_matter <- function(mode, budget) {
  isTRUE(is.finite(budget)) || mode %in% c("estimate", "smoke")
}

spent_in_words <- function(run) {
  settings <- run$settings
  if (hours_matter(settings$mode, settings$budget)) {
    paste0(
      " Core hours: ",
      hours_in_words(hours_spent(run)),
      if (is.finite(settings$budget)) paste(" of", format(settings$budget)),
      " spent."
    )
  }
}

## `expected`: the hours of some tasks, by their names, NA when none of its
## datasets is back
expected_in_words <- function(run, expected) {
  unknown <- count_rows(run$tasks[names(expected)[is.na(expected)]])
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
  clock <- time_in_words(hours, run$settings$workers, run$cores_per_worker)
  # also "0.0": by the clock a fast dataset can take no time
  short <- hours / (max(1, run$settings$workers) * run$cores_per_worker) < 0.05
  paste0(
    if (!short) {
      if (more) "at least " else "about "
    },
    clock,
    if (more && short) " so far",
    " (",
    if (more && hours >= 0.05) "at least ",
    hours_in_words(hours),
    " core hours)",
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
