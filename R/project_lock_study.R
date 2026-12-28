## =====================================================================
##  One run at a time per study: a run that works on a study has a lock on it, the file
##  <project>/batches/<study>.running
##
##  A run that is killed leaves the file behind. It does not count any more when its process is
##  gone. Of another computer, such as another node of a cluster, that cannot be seen. So a run
##  also gives a sign of life every minute: the time of the file.
## =====================================================================

## Without a sign of life for this long, a run on another computer is gone
seconds_until_gone <- 600

lock_file <- function(plan_file) {
  name <- sub("[.]csv$", "", basename(plan_file))
  file.path(dirname(dirname(plan_file)), "batches", paste0(name, ".running"))
}

## Gives what is in the file, to see later that the lock is still this run's
lock_study <- function(file) {
  stop_when_running(file)
  now <- ps::ps_handle()
  lock <- c(
    computer = Sys.info()[["nodename"]],
    process = ps::ps_pid(now),
    process_started = seconds_of(now),
    since = format(Sys.time(), "%Y-%m-%d %H:%M"),
    run = basename(tempfile("")) # two runs at the same moment
  )
  write_whole(file, function(partial) write.dcf(as.data.frame(as.list(lock)), partial))
  readLines(file)
}

unlock_study <- function(file, lock) {
  if (is_own_lock(file, lock)) {
    unlink(file)
  }
  # a plan with a mistake leaves nothing behind
  if (length(list.files(dirname(file), all.files = TRUE, no.. = TRUE)) == 0) {
    unlink(dirname(file), recursive = TRUE)
  }
}

## The sign of life. An error when another run has the study now
keep_lock <- function(file, lock) {
  if (!is_own_lock(file, lock)) {
    stop(
      "This run stops, because another one has taken over: ",
      file,
      " has changed",
      call. = FALSE
    )
  }
  Sys.setFileTime(file, Sys.time())
}

is_own_lock <- function(file, lock) file.exists(file) && identical(readLines(file), lock)

stop_when_running <- function(file, wait = seconds_until_gone) {
  if (!file.exists(file)) {
    return(invisible())
  }
  lock <- as.list(read.dcf(file)[1, ])
  here <- lock$computer == Sys.info()[["nodename"]]
  if (if (here) is_other_process(lock) else gives_sign_of_life(file, lock$computer, wait)) {
    stop(
      sub("[.]running$", "", basename(file)),
      " is already running, since ",
      lock$since,
      if (here) c(" in process ", lock$process) else c(" on ", lock$computer),
      ". Wait until it is done, or stop it first",
      call. = FALSE
    )
  }
}

## Does the process still exist, and is it not this one? Numbers of processes are used again,
## so it must also have started at the same time
is_other_process <- function(lock) {
  number <- as.integer(lock$process)
  started <- tryCatch(seconds_of(ps::ps_handle(number)), error = function(e) "gone")
  number != Sys.getpid() && started == lock$process_started
}

seconds_of <- function(process) sprintf("%.0f", as.numeric(ps::ps_create_time(process)))

gives_sign_of_life <- function(file, computer, wait) {
  last <- file.mtime(file)
  left <- min(wait, wait - as.numeric(difftime(Sys.time(), last, units = "secs")))
  if (left > 0) {
    message(
      "This study was running on ",
      computer,
      ". Looking if it still is, for at most ",
      ceiling(left / 60),
      " minutes"
    )
  }
  until <- Sys.time() + left
  while (Sys.time() < until) {
    Sys.sleep(min(5, wait / 10))
    if (!file.exists(file)) {
      return(FALSE) # it is done
    }
    if (file.mtime(file) != last) {
      return(TRUE)
    }
  }
  FALSE
}
