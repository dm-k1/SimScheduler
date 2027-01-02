## A lock as another run would have made it, by default one that is still there:
## the process that started this one
lock_of <- function(
  study,
  computer = Sys.info()[["nodename"]],
  started = NULL
) {
  process <- ps::ps_handle(ps::ps_ppid())
  lock <- data.frame(
    computer,
    process = ps::ps_pid(process),
    process_started = started %||% seconds_of(process),
    since = "2026-12-28 09:00",
    run = "other"
  )
  file <- lock_file(given_of(study))
  dir.create(dirname(file), showWarnings = FALSE)
  write.dcf(lock, file)
  file
}

test_that("a study that is running is not run again, and its files stay as they are", {
  study <- local_study()
  good <- local_study(name = "good")
  file <- lock_of(study)
  before <- readLines(file)
  expect_error(
    quiet_run(study, good),
    "fake is already running, since 2026-12-28 09:00"
  )
  expect_identical(readLines(file), before)
  expect_length(saved_files(study), 0)
  expect_false(file.exists(file.path(dirname(file), "good.running")))
  # a dry run works on a copy
  expect_no_error(quiet_run(study, mode = "smoke"))
})

test_that("a lock that a crash left behind does not count", {
  study <- local_study()
  file <- lock_of(study, started = "1")
  expect_identical(quiet_run(study)$status, c("done", "done"))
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
  study <- local_study()
  file <- lock_file(given_of(study))
  lock <- lock_study(file)
  Sys.setFileTime(file, Sys.time() - 3600)
  locks <- stats::setNames(list(lock), file)
  check_locks(locks)
  expect_lt(
    as.numeric(difftime(Sys.time(), file.mtime(file), units = "secs")),
    60
  )
  lock_of(study)
  expect_error(check_locks(locks), "another one has taken over")
  unlock_studies(locks)
  expect_true(file.exists(file))
})

test_that("nothing is left behind by a study with a mistake", {
  study <- local_study(
    "n = 1",
    "precision_measure = measure_own(1), first_datasets = 0"
  )
  expect_error(quiet_run(study), "`first_datasets` must be")
  expect_false(dir.exists(file.path(project_of(study), "batches")))
})
