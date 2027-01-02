## =====================================================================
##  What watch_progress() shows: the lines, made of what it read. It reads and
##  writes nothing itself
## =====================================================================

## `run`: what read_run() gives. `high`, `wide`: the size of the window. Gives a
## line of text for each line on the screen
dashboard <- function(
  run,
  high,
  wide,
  now = Sys.time(),
  colours = TRUE,
  core_hours = FALSE
) {
  tasks <- run$tasks
  top <- lines_of_run(run, now, core_hours)
  if (!is.null(tasks) && nrow(tasks) > 0) {
    top <- c(top, lines_of_studies(tasks, run$about))
    if (is_over_now(run)) {
      tasks$batches_running <- 0
      tasks$running_since <- as.POSIXct(NA)
    }
    tasks <- in_order(tasks, now)
  }
  top <- c(top, "")
  happened <- run$events
  if (!is.null(happened)) {
    happened <- happened[order(happened$at, decreasing = TRUE), ]
  }

  # both lists have a header, and an empty line is between them
  room <- max(4, high - length(top) - 3)
  running <- NROW(tasks)
  for_events <- min(NROW(happened), max(4, floor(0.4 * room)))
  shown <- max(1, min(running, room - for_events))
  events <- max(0, min(NROW(happened), room - min(running, shown)))
  lines <- c(
    top,
    if (running > 0) {
      header <- if (is_over_now(run)) "NOT DONE" else "RUNNING"
      c(lines_of_tasks(tasks, shown, now, wide, header), "")
    },
    if (events > 0) lines_of_events(happened[seq_len(events), ], run, wide)
  )
  lines <- utils::head(lines, high)
  if (is.finite(wide)) {
    lines <- cut_lines(lines, wide)
  }
  if (colours) lines else cli::ansi_strip(lines)
}

## Our own colours: cli leaves them out when it does not see a terminal
in_colour <- function(text, code) sprintf("\033[%dm%s\033[0m", code, text)
bold <- 1
faint <- 2
red <- 31
green <- 32
yellow <- 33

## A line that is longer than the window would become two
cut_lines <- function(lines, wide) {
  plain <- cli::ansi_strip(lines)
  long <- nchar(plain) > wide
  colour <- regmatches(lines, regexpr("^\033\\[[0-9]+m", lines))
  coloured <- grepl("^\033\\[[0-9]+m", lines)
  cut <- substr(plain, 1, wide)
  cut[coloured] <- paste0(colour, cut[coloured], "\033[0m")
  ifelse(long, cut, lines)
}


## ---- The whole run ----------------------------------------------------------

lines_of_run <- function(run, now, core_hours = FALSE) {
  about <- run$about
  silent <- max(0, seconds_between(about$updated, now))
  over <- is_over_now(run)
  title <- if (about$mode == "estimate") "Estimate" else "Run"
  ran <- seconds_between(about$started, if (over) about$updated else now)
  first <- if (about$state == "starting") {
    paste0(title, ": reads what is saved, and compares the code.")
  } else if (over) {
    sprintf(
      "%s: %s at %s, after %s.",
      title,
      about$state,
      format(about$updated, "%H:%M:%S", tz = ""),
      as_clock(ran)
    )
  } else {
    # it goes on between two times that the run writes
    about$seconds_left <- max(0, about$seconds_left - silent)
    left <- c(seconds = about$seconds_left, about)
    sprintf("%s: running %s. %s", title, as_clock(ran), left_in_words(left))
  }
  c(
    in_colour(first, bold),
    if (!is.null(about$seconds_after)) {
      after_in_words(c(after = about$seconds_after, about))
    },
    if (!is.null(run$tasks)) {
      paste0(
        failed_in_words(sum(run$tasks$failed)),
        if (!over) paste0("     ", workers_in_words(about$busy, about$workers)),
        if (core_hours || hours_matter(about$mode, about$budget)) {
          sprintf("     Core hours: %.1f", about$core_hours)
        },
        if (is.finite(about$budget)) sprintf(" of %s", format(about$budget))
      )
    },
    if (!over && silent > 60) {
      text <- sprintf("No news from the run for %s.", as_clock(silent))
      # without workers it says nothing while a batch runs
      if (about$workers > 0) {
        in_colour(paste(text, "Has it stopped?"), red)
      } else {
        text
      }
    }
  )
}

failed_in_words <- function(failed) {
  if (failed == 0) {
    "No failed datasets."
  } else {
    in_colour(
      sprintf(
        "%d failed %s.",
        failed,
        if (failed == 1) "dataset" else "datasets"
      ),
      red
    )
  }
}

## A line per study: how many datasets are back of those that this run needs
## so far, and how many of its groups are ready
lines_of_studies <- function(tasks, about) {
  names <- short_studies(tasks$study)
  estimate <- about$mode == "estimate"
  each <- lapply(
    split(tasks, factor(tasks$study, unique(tasks$study))),
    function(some) {
      aside <- startsWith(some$status, "set aside")
      back <- sum((some$asked_for - some$still_needed)[!aside])
      needed <- back + sum(some$to_run)
      over <- vapply(
        split(some$status, some$group),
        function(status) !any(status %in% c("waiting", "running")),
        NA
      )
      list(
        name = names[[some$study[1]]],
        share = if (needed > 0) back / needed else 1,
        back = back,
        needed = needed,
        over = sum(over),
        groups = length(over),
        # with a fixed number it is known how many it takes
        at_least = !estimate &&
          any(some$to_run > 0 & some$precision_measure != "measure_count")
      )
    }
  )
  column <- function(name, type) unname(vapply(each, `[[`, type, name))
  number <- function(x) formatC(x, format = "d", big.mark = ",")
  paste0(
    "  ",
    left_aligned(column("name", "")),
    "  ",
    vapply(column("share", 1), bar, ""),
    "  ",
    of_in_columns(column("over", 1L), column("groups", 1L)),
    if (estimate) " tasks ready   " else " tasks done   ",
    right_aligned(number(column("back", 1))),
    right_aligned(ifelse(column("at_least", NA), " of at least ", " of ")),
    right_aligned(number(column("needed", 1))),
    " datasets"
  )
}

## Full only when it is really all
bar <- function(share, long = 10) {
  signs <- if (l10n_info()$`UTF-8`) c("\u2588", "\u2591") else c("#", "-")
  full <- floor(share * long + 1e-9)
  paste0(strrep(signs[1], full), strrep(signs[2], long - full))
}


## ---- The tasks that run -----------------------------------------------------

## Those that are not over. First what is late, then what a worker has now, and
## each with the newest batch first. Of what is late, the longest is first
in_order <- function(tasks, now) {
  tasks$late <- is_late(tasks, now)
  tasks$short <- short_studies(tasks$study)[tasks$study]
  tasks$waiting <- tasks$to_run > 0 &
    tasks$batches_running == 0 &
    is.na(tasks$last_back)
  open <- tasks[tasks$to_run > 0 | tasks$batches_running > 0, ]
  newest <- ifelse(
    open$late,
    as.numeric(open$running_since),
    -as.numeric(open$last_back)
  )
  open[order(open$waiting, !open$late, open$batches_running == 0, newest), ]
}

## A batch that takes over three times as long as usual. For one of a few
## seconds that says nothing
is_late <- function(tasks, now) {
  usual <- tasks$seconds_per_dataset * tasks$batch
  takes <- seconds_between(tasks$running_since, now)
  !is.na(usual) & !is.na(takes) & takes > pmax(60, 3 * usual)
}

lines_of_tasks <- function(tasks, shown, now, wide, header) {
  started <- tasks[!tasks$waiting, ]
  waiting <- sum(tasks$waiting)
  # the line that counts the others takes the place of one
  if (nrow(started) > shown || waiting > 0) {
    shown <- max(1, shown - 1)
  }
  show <- utils::head(started, shown)
  back <- show$asked_for - show$still_needed
  numbers <- paste(
    right_aligned(c("datasets", of_in_columns(back, back + show$to_run))),
    right_aligned(c("batches", show$batches_back)),
    right_aligned(c("running", show$batches_running)),
    right_aligned(c("last batch", last_batch(show, now))),
    sep = "  "
  )
  names <- names_of_tasks(show, tasks, wide - nchar(numbers[1]) - 2, header)
  lines <- paste0(names, "  ", numbers)
  colour <- c(bold, ifelse(show$late, red, NA))
  others <- c(
    if (nrow(started) > nrow(show)) {
      paste(nrow(started) - nrow(show), "more")
    },
    if (waiting > 0) paste(waiting, "not started yet")
  )
  c(
    ifelse(is.na(colour), lines, in_colour(lines, colour)),
    if (length(others) > 0) {
      in_colour(paste("... and", paste(others, collapse = ", ")), faint)
    }
  )
}

## "5 s ago", or of a late task "runs 9 min now". The numbers, the units and the
## last words are each under those of the other lines
last_batch <- function(show, now) {
  since <- show$last_back
  since[show$late] <- show$running_since[show$late]
  seconds <- pmax(0, seconds_between(since, now))
  known <- !is.na(seconds)
  size <- 1 + (seconds >= 100) + (seconds >= 100 * 60)
  number <- ifelse(
    size == 3,
    sprintf("%.1f", seconds / 3600),
    sprintf("%.0f", seconds / c(1, 60, 3600)[size])
  )
  text <- paste(
    left_aligned(ifelse(show$late, "runs", "")),
    right_aligned(ifelse(known, number, "")),
    left_aligned(ifelse(known, c("s", "min", "h")[size], "")),
    ifelse(show$late, "now", "ago")
  )
  ifelse(known, text, "")
}

seconds_between <- function(from, to) {
  as.numeric(difftime(to, from, units = "secs"))
}


## ---- What happened ----------------------------------------------------------

lines_of_events <- function(events, run, wide) {
  colour <- ifelse(
    events$kind == "done",
    green,
    ifelse(events$kind == "needs", yellow, red)
  )
  names <- short_studies(c(run$tasks$study, events$study))
  what <- paste(
    right_aligned(events$kind),
    right_aligned(events$count),
    events$note
  )
  room <- wide - 14 - max(nchar(names)) - min(40, max(nchar(what)))
  lines <- paste(
    format(events$at, "%H:%M:%S", tz = ""),
    left_aligned(names[events$study]),
    left_aligned(short_event_names(
      events$setting,
      max(16, room),
      events$study,
      run$tasks
    )),
    what,
    sep = "  "
  )
  c(
    in_colour("WHAT HAPPENED, newest first", bold),
    in_colour(lines, colour)
  )
}


## ---- Names that fit ---------------------------------------------------------

## The study, the task and its method, in `room` characters, below a line with
## what they are. `header`: above the study
names_of_tasks <- function(show, tasks, room, header) {
  study <- left_aligned(c(header, show$short))
  room <- room - nchar(study[1]) - 2
  task <- show$setting
  if (all(is.na(show$method))) {
    task <- short_names(task, max(16, room), show$study, tasks)
    return(paste(study, left_aligned(c("setting", task)), sep = "  "))
  }
  method <- ifelse(is.na(show$method), "", show$method)
  fitted <- fit_both(task, method, room - 2, show$study, tasks)
  paste(
    study,
    left_aligned(c("setting", fitted$task)),
    left_aligned(c("method", fitted$method)),
    sep = "  "
  )
}

## The names of the tasks and those of their methods, together in `room`
## characters. First what they share goes, and only then a part of the middle:
## that can be what tells two methods apart
fit_both <- function(task, method, room, studies, tasks) {
  widest <- function(names) max(nchar(names), 0)
  if (widest(task) + widest(method) > room) {
    method <- without_shared(method, studies, methods_as_names(tasks))
    # at least 22 stay for a method
    needs <- widest(without_shared(task, studies, tasks))
    for_task <- max(16, room - widest(method), min(needs, room - 22))
    task <- short_names(task, for_task, studies, tasks)
    method <- cut_middle(method, max(22, room - widest(task)))
  }
  list(task = task, method = method)
}

## The methods in the place of the tasks, for without_shared()
methods_as_names <- function(tasks) {
  known <- tasks[!is.na(tasks$method), ]
  data.frame(study = known$study, setting = known$method)
}

## The beginning of a study's name that no other study has: 3b_fixed and
## 3b_prior, but 2a. Gives them by their whole names
short_studies <- function(studies) {
  studies <- unique(studies)
  parts <- strsplit(studies, "_", fixed = TRUE)
  first <- function(i, n) paste(utils::head(parts[[i]], n), collapse = "_")
  short <- vapply(
    seq_along(studies),
    function(i) {
      for (n in seq_along(parts[[i]])) {
        name <- first(i, n)
        others <- vapply(setdiff(seq_along(studies), i), first, "", n = n)
        if (!name %in% others) return(name)
      }
      studies[i]
    },
    ""
  )
  stats::setNames(short, studies)
}

## Names of tasks that fit. First the parts go that they share. Then the middle
short_names <- function(names, wide, studies, tasks) {
  if (max(nchar(names), 0) <= wide) {
    return(names)
  }
  cut_middle(without_shared(names, studies, tasks), wide)
}

## Without the parts that all tasks of the study with the same beginning have,
## because they do not tell those apart. `studies`: of each name. `tasks`: all
## there are, with study and setting
without_shared <- function(names, studies, tasks) {
  parts <- strsplit(names, "_", fixed = TRUE)
  known <- unique(tasks[c("study", "setting")])
  known_parts <- strsplit(as.character(known$setting), "_", fixed = TRUE)
  begins <- vapply(known_parts, `[`, "", 1)
  vapply(
    seq_along(names),
    function(i) {
      own <- parts[[i]]
      like_it <- known_parts[known$study == studies[i] & begins == own[1]]
      if (length(like_it) < 2) {
        return(names[[i]])
      }
      same <- Reduce(intersect, like_it)
      keep <- seq_along(own) == 1 | !own %in% same
      paste(own[keep], collapse = "_")
    },
    ""
  )
}

## The names of what happened: of a task, or <task>/<method>
short_event_names <- function(names, wide, studies, tasks) {
  if (max(nchar(names), 0) <= wide) {
    return(names)
  }
  with_method <- grepl("/", names, fixed = TRUE)
  short <- without_shared(sub("/.*", "", names), studies, tasks)
  if (any(with_method)) {
    methods <- methods_as_names(tasks)
    methods$setting <- as_file_name(methods$setting) # as in the name of its folder
    method <- without_shared(
      sub("^[^/]*/", "", names[with_method]),
      studies[with_method],
      methods
    )
    short[with_method] <- paste0(short[with_method], "/", method)
  }
  cut_middle(short, wide)
}

## The end often tells tasks apart, so what goes is in the middle
cut_middle <- function(names, wide) {
  long <- nchar(names) > wide
  begin <- floor((wide - 2) / 2)
  end <- wide - 2 - begin
  cut <- paste0(
    substr(names, 1, begin),
    "..",
    substr(names, nchar(names) - end + 1, nchar(names))
  )
  ifelse(long, cut, names)
}

left_aligned <- function(text) formatC(text, width = -max(nchar(text), 0))
right_aligned <- function(text) {
  formatC(as.character(text), width = max(nchar(text), 0))
}

## "20 of 165", with both numbers right under those of the other lines
of_in_columns <- function(some, all) {
  paste(right_aligned(some), "of", right_aligned(all))
}
