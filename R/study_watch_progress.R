#' Watch a run while it is busy
#'
#' Shows how far a run is, in a terminal, and keeps it up to date. At the top is
#' the whole run: how long it runs, the time that is left, the workers and each
#' study. Below that is a line for each task (with `methods`: each method) that
#' is running, and then what happened, newest first: what is done, needs more
#' datasets or has a dataset that failed.
#'
#' Start it in a second terminal, in the folder where the run was started:
#'
#' ```
#' Rscript -e 'SimScheduler::watch_progress()'
#' ```
#'
#' It only reads the small files that the run writes in `progress/`, every few
#' seconds. So you can start it and stop it (Ctrl+C) at any time, and more than
#' once: the run does not notice. It waits when there is no run yet, and stops
#' by itself when the run is over.
#'
#' As many tasks are shown as fit in the window, and the others are counted. A
#' task with a batch that takes more than three times as long as usual is on
#' top, in red. After that come the tasks that a worker has now, with the newest
#' batch first, and those that wait for their turn. A name that is too long for
#' the window loses the parts that all tasks like it have, and then its middle.
#'
#' When there is no terminal, as in a log file or the console of RStudio, it
#' shows once how far the run is.
#'
#' @section On another computer:
#' For a run on a server or a cluster, start it there, for instance with
#' `ssh -t <server>`. It also works on a copy of the folder `progress/`, if you
#' keep that up to date.
#'
#' @param folder The project folder, with `progress/` in it. `NULL`: the working
#'   folder, or one in it. When there are more, the run that wrote last.
#' @param seconds How often it looks for something new.
#' @param once Show it once, and do not wait for the end?
#' @returns Nothing. It is called for what it shows.
#' @family running
#' @export
#' @examples
#' study <- example_study()
#' run_simulations(study, workers = 0, budget = 1)
#' watch_progress(dirname(dirname(study)), once = TRUE)
watch_progress <- function(
  folder = NULL,
  seconds = 2,
  once = !isatty(stdout())
) {
  if (
    !is.numeric(seconds) || length(seconds) != 1 || !(seconds > 0) %in% TRUE
  ) {
    cli::cli_abort("{.arg seconds} must be one number above 0.")
  }
  run <- read_run(folder)
  if (is.null(run)) {
    # nolint next: object_usage_linter. In the message.
    progress <- file.path(folder %||% getwd(), "progress")
    text <- c(
      "There is no run in {.file {progress}}.",
      i = "Start this in the folder where the run was started, or give {.arg folder}."
    )
    if (once) {
      cli::cli_abort(text)
    }
    cli::cli_inform(c(text, i = "It waits for a run. Ctrl+C stops it."))
    while (is.null(run)) {
      Sys.sleep(seconds)
      run <- read_run(folder)
    }
  }
  if (once) {
    writeLines(dashboard(run, high = Inf, wide = Inf, colours = FALSE))
    return(invisible())
  }
  # no cursor, and an empty screen
  cat("\033[?25l\033[2J")
  on.exit(cat("\033[?25h\n"))
  tryCatch(
    repeat {
      size <- window_size()
      show_lines(dashboard(run, high = size[1] - 1, wide = size[2] - 1))
      if (is_over_now(run)) {
        break
      }
      Sys.sleep(seconds)
      # NULL: the files are being replaced, or gone
      run <- read_run(folder) %||% run
    },
    interrupt = function(e) NULL
  )
  invisible()
}

is_over_now <- function(run) !run$about$state %in% c("starting", "running")

## Over the old lines, so that the screen does not flash
show_lines <- function(lines) {
  cat(
    "\033[H",
    paste0(lines, "\033[K", collapse = "\n"),
    "\033[J",
    sep = ""
  )
  flush(stdout())
}

## Lines and columns, also after the window changed
window_size <- function() {
  size <- tryCatch(
    suppressWarnings(system2(
      "sh",
      c("-c", shQuote("stty size < /dev/tty")),
      stdout = TRUE,
      stderr = FALSE
    )),
    error = function(e) ""
  )
  size <- suppressWarnings(as.integer(strsplit(size[1], " ")[[1]]))
  if (length(size) == 2 && !anyNA(size) && all(size > 0)) {
    size
  } else {
    c(30L, cli::console_width())
  }
}


## ---- Reading the files ------------------------------------------------------

## The run that wrote last: list(about, tasks, events). `tasks` and `events`:
## data frames of all its studies in this folder, NULL when there is nothing
## yet. NULL when there is no run
read_run <- function(folder = NULL) {
  folders <- if (is.null(folder)) c(".", "*") else folder
  files <- Sys.glob(file.path(folders, "progress", "*.dcf"))
  all <- Filter(Negate(is.null), lapply(files, read_about))
  if (length(all) == 0) {
    return(NULL)
  }
  last <- which.max(vapply(all, function(one) as.numeric(one$updated), 1))
  same <- vapply(all, function(one) one$run == all[[last]]$run, NA)
  studies <- vapply(all[same], `[[`, "", "file")
  about <- all[[last]]
  # what is there can be of an earlier run
  tasks <- if (about$state != "starting") {
    do.call(rbind, lapply(studies, read_tasks))
  }
  list(
    about = about,
    tasks = tasks,
    events = do.call(rbind, lapply(studies, read_events))
  )
}

## NULL when the file cannot be read just now
read_about <- function(file) {
  about <- tryCatch(
    as.list(read.dcf(file)[1, ]),
    error = function(e) NULL,
    warning = function(w) NULL
  )
  if (is.null(about$run) || is.null(about$updated)) {
    return(NULL)
  }
  about$file <- file
  times <- c("started", "updated")
  about[times] <- lapply(about[times], from_utc)
  texts <- c("run", "mode", "state", "file", times)
  numbers <- setdiff(names(about), c(texts, "at_least", "after_at_least"))
  about[numbers] <- lapply(about[numbers], as.numeric)
  yes_or_no <- intersect(c("at_least", "after_at_least"), names(about))
  about[yes_or_no] <- lapply(about[yes_or_no], as.logical)
  # the file has no line for what is not known yet
  if (!is.null(about$not_timed) && is.null(about$seconds_left)) {
    about$seconds_left <- NA_real_
  }
  if (!is.null(about$not_measured) && is.null(about$seconds_after)) {
    about$seconds_after <- NA_real_
  }
  about
}

read_tasks <- function(run_file) {
  file <- sub("[.]dcf$", ".csv", run_file)
  if (!file.exists(file)) {
    return(NULL)
  }
  text <- c("study", "task", "method", "group", "stop_rule", "status")
  tasks <- tryCatch(
    utils::read.csv(
      file,
      colClasses = stats::setNames(rep("character", length(text)), text)
    ),
    error = function(e) NULL
  )
  # a table of an older version does not say what runs
  if (!"to_run" %in% names(tasks)) {
    return(NULL)
  }
  times <- c("last_back", "running_since")
  tasks[times] <- lapply(tasks[times], from_utc)
  tasks
}

read_events <- function(run_file) {
  file <- sub("[.]dcf$", ".log", run_file)
  if (!file.exists(file)) {
    return(NULL)
  }
  lines <- readLines(file, warn = FALSE, encoding = "UTF-8")
  parts <- strsplit(lines, "\t", fixed = TRUE)
  parts <- parts[lengths(parts) == 5] # the last line can be half written
  if (length(parts) == 0) {
    return(NULL)
  }
  part <- function(i) vapply(parts, `[[`, "", i)
  data.frame(
    at = from_utc(part(1)),
    study = sub("[.]log$", "", basename(file)),
    kind = part(2),
    task = part(3),
    count = part(4),
    note = part(5)
  )
}

from_utc <- function(text) {
  as.POSIXct(as.character(text), format = "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
}
