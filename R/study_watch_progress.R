#' Watch a run while it is busy
#'
#' Shows how far a run is, in a terminal, and keeps it up to date. At the top is
#' the whole run: how long it runs, the time that is left, the workers and each
#' study. Below that is a line for each setting (with `methods`: each method) that
#' is running, and then what happened, newest first: what is done, needs more
#' datasets or has a dataset that failed.
#'
#' A run in a terminal shows this by itself; see `progress` in [simulation()].
#' For any other run, start it in a second terminal, in the folder where the run
#' was started:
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
#' As many settings are shown as fit in the window, and the others are counted. A
#' setting with a batch that takes more than three times as long as usual is on
#' top, in red. After that come the settings that a worker has now, with the newest
#' batch first, and those that wait for their turn. A name that is too long for
#' the window loses the parts that all settings like it have, and then its middle.
#'
#' When there is no terminal, as in a log file or the console of RStudio, it
#' shows once how far the run is.
#'
#' It has a screen of its own. When it stops you get back what was there, with
#' the first lines of the dashboard below it.
#'
#' @section On another computer:
#' For a run on a server or a cluster, start it there, for instance with
#' `ssh -t <server>`. It also works on a copy of the folder `progress/`, if you
#' keep that up to date. Copy a file also when only its time changed and not its
#' size: with `aws s3 sync` that is `--exact-timestamps`.
#'
#' @param folder The project folder, with `progress/` in it. `NULL`: the working
#'   folder, or one in it. When there are more, the run that wrote last.
#' @param seconds How often it looks for something new.
#' @param core_hours Show the core hours too? They are always there when the run
#'   has a `budget`, and for an estimate and a smoke test.
#' @param once Show it once, and do not wait for the end?
#' @returns Nothing. It is called for what it shows.
#' @family running
#' @export
#' @examples
#' old <- setwd(example_study())
#' simulation("plan/t_interval.csv", workers = 0)
#' watch_progress(once = TRUE)
#' setwd(old)
watch_progress <- function(
  folder = NULL,
  seconds = 2,
  core_hours = FALSE,
  once = !isatty(stdout())
) {
  if (
    !is.numeric(seconds) || length(seconds) != 1 || !(seconds > 0) %in% TRUE
  ) {
    cli::cli_abort("{.arg seconds} must be one number above 0.")
  }
  if (!isTRUE(core_hours) && !isFALSE(core_hours)) {
    cli::cli_abort("{.arg core_hours} must be TRUE or FALSE.")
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
    writeLines(dashboard(
      run,
      high = Inf,
      wide = Inf,
      core_hours = core_hours,
      colours = FALSE
    ))
    return(invisible())
  }
  last <- NULL
  # it can be stopped at any time, and what it showed last stays as a summary
  on.exit(writeLines(utils::head(last, match("", last, length(last) + 1) - 1)))
  tryCatch(
    on_own_screen(
      repeat {
        last <- draw_dashboard(run, core_hours)
        if (is_over_now(run)) {
          break
        }
        Sys.sleep(seconds)
        # NULL: the files are being replaced, or gone
        run <- read_run(folder) %||% run
      }
    ),
    interrupt = function(e) NULL
  )
  invisible()
}

is_over_now <- function(run) !run$about$state %in% c("starting", "running")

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
  read_run_files(Sys.glob(file.path(folders, "progress", "*.dcf")))
}

read_run_files <- function(files) {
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
  text <- c(
    "study",
    "setting",
    "method",
    "group",
    "precision_measure",
    "status"
  )
  tasks <- tryCatch(
    utils::read.csv(
      file,
      colClasses = stats::setNames(rep("character", length(text)), text)
    ),
    error = function(e) NULL
  )
  # a table of an older version does not say what runs
  if (!all(c("to_run", "setting") %in% names(tasks))) {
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
    setting = part(3),
    count = part(4),
    note = part(5)
  )
}

from_utc <- function(text) {
  as.POSIXct(as.character(text), format = "%Y-%m-%dT%H:%M:%SZ", tz = "UTC")
}
