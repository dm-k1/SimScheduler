## =====================================================================
##  What a run shows of itself while it is busy: the dashboard of
##  watch_progress() in a terminal, one line in the console of RStudio, and
##  messages everywhere else
## =====================================================================

ways_to_show <- c("dashboard", "messages", "nothing")

## `show`: `progress` of run_simulations(). Gives "dashboard", "line", "messages" or
## "nothing". A session that nobody looks at gets messages: Rscript, a test, a
## document, or output that goes to a file
pick_show <- function(show, mode) {
  if (!is.null(show) && !(is.character(show) && all(show %in% ways_to_show))) {
    show <- character()
  }
  if (!is.null(show) && length(show) != 1) {
    cli::cli_abort(
      "{.arg progress} must be one of {.or {.val {ways_to_show}}}, or NULL.",
      call = called_function()
    )
  }
  if (mode == "dry" && !identical(show, "nothing")) {
    return("messages")
  }
  if (is.null(show)) {
    show <- if (someone_looks()) "dashboard" else "messages"
  }
  if (show != "dashboard") {
    show
  } else if (can_draw()) {
    "dashboard"
  } else if (is_rstudio_console()) {
    "line"
  } else {
    "messages"
  }
}

someone_looks <- function() {
  interactive() && Sys.getenv("TESTTHAT") != "true" && sink.number() == 0
}

can_draw <- function() isatty(stdout()) && cli::is_ansi_tty(stdout())

is_rstudio_console <- function() {
  interactive() && Sys.getenv("RSTUDIO") == "1" && !isatty(stdout())
}

## Runs `code`, the work of a run, with its live view
with_live_view <- function(run, code) {
  show <- run$settings$progress
  if (show == "dashboard") {
    run$draws <- TRUE
    on.exit(run$draws <- FALSE)
    on_own_screen(code)
  } else if (show == "line") {
    on.exit(clear_line())
    # a message begins on an empty line
    withCallingHandlers(code, message = function(m) clear_line())
  } else {
    code
  }
}

## After the files in progress/ are written: the dashboard is made of them
draw_live <- function(run) {
  if (isTRUE(run$draws)) {
    files <- unname(vapply(run$studies, run_file, ""))
    draw_dashboard(read_run_files(files))
  } else if (run$settings$progress == "line") {
    clear_line()
    cat(substr(line_of_run(run), 1, cli::console_width() - 1))
    utils::flush.console()
  }
}

line_of_run <- function(run) {
  over <- vapply(names(run$groups), function(group) is_over(run, group), NA)
  sprintf(
    "Running %s. %d of %d tasks ready. %s",
    as_clock(seconds_since(run$started)),
    sum(over),
    length(over),
    left_in_words(time_left(run))
  )
}

clear_line <- function() {
  cat("\r", strrep(" ", cli::console_width() - 1), "\r", sep = "")
}


## ---- A screen of its own ----------------------------------------------------

## Runs `code` on an empty screen, and gives back what was there: also after
## Ctrl+C, and before the text of an error, which would disappear with the
## screen. Messages and warnings wait until then
on_own_screen <- function(code) {
  open <- TRUE
  kept <- list()
  close <- function() {
    if (open) {
      open <<- FALSE
      give_screen_back()
    }
  }
  keep <- function(restart) {
    function(condition) {
      if (open) {
        # a study can give one for every dataset
        kept <<- utils::tail(c(kept, list(condition)), 100)
        invokeRestart(restart)
      }
    }
  }
  # no cursor, and an empty screen
  cat("\033[?1049h\033[?25l\033[2J")
  on.exit({
    close()
    for (condition in kept) {
      if (inherits(condition, "message")) {
        message(condition)
      } else {
        warning(condition)
      }
    }
  })
  withCallingHandlers(
    code,
    message = keep("muffleMessage"),
    warning = keep("muffleWarning"),
    error = function(e) close()
  )
}

give_screen_back <- function() {
  cat("\033[?25h\033[?1049l")
  flush(stdout())
}

## Over the old lines, so that the screen does not flash. Gives the lines
draw_dashboard <- function(run, core_hours = FALSE) {
  if (is.null(run)) {
    return(invisible())
  }
  size <- window_size()
  lines <- dashboard(
    run,
    high = size[1] - 1,
    wide = size[2] - 1,
    core_hours = core_hours
  )
  cat(
    "\033[H",
    paste0(lines, "\033[K", collapse = "\n"),
    "\033[J",
    sep = ""
  )
  flush(stdout())
  invisible(lines)
}
