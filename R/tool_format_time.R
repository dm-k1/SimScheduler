## =====================================================================
##  Hours and seconds in words
## =====================================================================

hours_in_words <- function(hours, about = "") {
  if (hours > 0 && hours < 0.05) {
    "less than 0.1"
  } else {
    sprintf("%s%.1f", about, hours)
  }
}

## Core hours as time on the clock, when no worker ever waits
time_in_words <- function(hours, workers, cores_per_worker) {
  workers <- max(1, workers)
  hours <- hours / (workers * cores_per_worker)
  paste0(
    hours_in_words(hours),
    " hours on ",
    workers,
    if (workers == 1) " worker" else " workers"
  )
}

## As a clock: hours, minutes and seconds
as_clock <- function(seconds) {
  seconds <- round(max(0, seconds))
  sprintf(
    "%.0f:%02.0f:%02.0f",
    seconds %/% 3600,
    (seconds %/% 60) %% 60,
    seconds %% 60
  )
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
