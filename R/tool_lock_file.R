## =====================================================================
##  A lock on a file name: one process at a time has it. The lock is a file that says whose it is
##
##  A process that is killed leaves the file behind. It does not count any more when its process is
##  gone. Of another computer, such as another node of a cluster, that cannot be seen. So the owner
##  also gives a sign of life every minute: the time of the file.
## =====================================================================

## Without a sign of life for this long, a run on another computer is gone
seconds_until_gone <- 600

## `what`: what is locked, for the messages. An error when another process has the lock. Gives what
## is in the file, to see later that the lock is still ours
take_lock <- function(file, what) {
  stop_when_locked(file, what)
  now <- ps::ps_handle()
  lock <- c(
    computer = Sys.info()[["nodename"]],
    process = ps::ps_pid(now),
    process_started = seconds_of(now),
    since = format(Sys.time(), "%Y-%m-%d %H:%M"),
    run = basename(tempfile("")) # two at the same moment
  )
  write_whole(file, function(partial) {
    write.dcf(as.data.frame(as.list(lock)), partial)
  })
  readLines(file)
}

## The sign of life. FALSE: another process has the lock now
keep_lock <- function(file, lock) {
  own <- is_own_lock(file, lock)
  if (own) {
    Sys.setFileTime(file, Sys.time())
  }
  own
}

release_lock <- function(file, lock) {
  if (is_own_lock(file, lock)) {
    unlink(file)
  }
}

is_own_lock <- function(file, lock) {
  file.exists(file) && identical(readLines(file), lock)
}

stop_when_locked <- function(file, what, wait = seconds_until_gone) {
  if (!file.exists(file)) {
    return(invisible())
  }
  lock <- as.list(read.dcf(file)[1, ])
  here <- lock$computer == Sys.info()[["nodename"]]
  if (
    if (here) {
      is_other_process(lock)
    } else {
      gives_sign_of_life(file, lock$computer, what, wait)
    }
  ) {
    # nolint next: object_usage_linter. In the message.
    where <- if (here) c("in process", lock$process) else c("on", lock$computer)
    cli::cli_abort(
      c(
        "{what} is already running, since {lock$since} {where[1]} {where[2]}.",
        i = "Wait until it is done, or stop it first."
      ),
      call = called_function()
    )
  }
}

## Does the process still exist, and is it not this one? Numbers of processes are used again,
## so it must also have started at the same time
is_other_process <- function(lock) {
  number <- as.integer(lock$process)
  started <- tryCatch(seconds_of(ps::ps_handle(number)), error = function(e) {
    "gone"
  })
  number != Sys.getpid() && started == lock$process_started
}

seconds_of <- function(process) {
  sprintf("%.0f", as.numeric(ps::ps_create_time(process)))
}

gives_sign_of_life <- function(file, computer, what, wait) {
  last <- file.mtime(file)
  left <- min(
    wait,
    wait - as.numeric(difftime(Sys.time(), last, units = "secs"))
  )
  if (left > 0) {
    message(
      what,
      " was running on ",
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
