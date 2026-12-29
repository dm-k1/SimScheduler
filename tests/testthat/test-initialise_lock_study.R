## A lock as another run would have made it, by default one that is still there:
## the process that started this one
lock_of <- function(plan, computer = Sys.info()[["nodename"]], started = NULL) {
  process <- ps::ps_handle(ps::ps_ppid())
  lock <- data.frame(
    computer,
    process = ps::ps_pid(process),
    process_started = started %||% seconds_of(process),
    since = "2026-12-28 09:00",
    run = "other"
  )
  file <- lock_file(plan)
  dir.create(dirname(file), showWarnings = FALSE)
  write.dcf(lock, file)
  file
}

test_that("a study that is running is not run again, and its files stay as they are", {
  plan <- local_study()
  good <- local_study(name = "good")
  file <- lock_of(plan)
  before <- readLines(file)
  expect_error(
    quiet_run(c(good, plan)),
    "fake is already running, since 2026-12-28 09:00"
  )
  expect_identical(readLines(file), before)
  expect_length(saved_files(plan), 0)
  expect_false(file.exists(lock_file(good)))
  # a dry run works on a copy
  expect_no_error(quiet_run(plan, mode = "smoke"))
})

test_that("a lock that a crash left behind does not count", {
  plan <- local_study()
  file <- lock_of(plan, started = "1")
  expect_identical(quiet_run(plan)$status, c("done", "done"))
  expect_false(file.exists(file))
})

test_that("a run on another computer counts as long as it gives a sign of life", {
  file <- lock_of(local_study(), computer = "another")
  expect_no_error(suppressMessages(stop_when_locked(file, "fake", wait = 0.5)))
  Sys.setFileTime(file, Sys.time() - 3600)
  expect_no_message(stop_when_locked(file, "fake"))
  Sys.setFileTime(file, Sys.time())
  local_mocked_bindings(
    Sys.sleep = function(time) Sys.setFileTime(file, Sys.time() + 60),
    .package = "base"
  )
  expect_error(
    suppressMessages(stop_when_locked(file, "fake")),
    "already running, since .* on another"
  )
})

test_that("a run stops when another one has taken over, and leaves its lock alone", {
  plan <- local_study()
  file <- lock_file(plan)
  lock <- lock_study(file)
  Sys.setFileTime(file, Sys.time() - 3600)
  locks <- stats::setNames(list(lock), file)
  check_locks(locks)
  expect_lt(
    as.numeric(difftime(Sys.time(), file.mtime(file), units = "secs")),
    60
  )
  lock_of(plan)
  expect_error(check_locks(locks), "another one has taken over")
  unlock_studies(locks)
  expect_true(file.exists(file))
})

test_that("nothing is left behind by a plan with a mistake", {
  plan <- local_study("arg_n,target_type,target\n1,mcse,1")
  expect_error(quiet_run(plan), "has no column `batch`")
  expect_false(dir.exists(file.path(project_of(plan), "batches")))
})
