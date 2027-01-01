test_that("changed code stops the run before anything runs or is overwritten", {
  study <- local_study()
  quiet_run(study, stop_if_changed = "1.0")
  before <- snapshot(study)
  stops <- function(why, ...) {
    expect_error(quiet_run(study, ...), why)
    expect_identical(snapshot(study), before)
  }
  stops("fake/number_n1: stop_if_changed", stop_if_changed = "2.0")
  # a function that number() calls
  change_study(study, "sd = n", "sd = n + 1")
  stops("fake/number_n2: draw", stop_if_changed = "1.0")
  # the measuring function, a comment and the target do not change saved batches
  change_study(study, "sd = n + 1", "sd = n")
  change_study(
    study,
    "number <- function(n) {",
    "number <- function(n) { # new"
  )
  change_study(study, "sd(results$value)", "0 * sd(results$value)")
  change_study(study, "0.3", "0.25")
  expect_identical(
    quiet_run(study, stop_if_changed = "1.0")$status,
    c("done", "done")
  )
  expect_identical(snapshot(study), before)
})

test_that("it says which tasks changed and what to do, also when a name has braces", {
  study <- local_study(name = "fake {n}")
  quiet_run(study, mode = "estimate")
  change_study(study, "sd = n", "sd = n + 1")
  expect_snapshot(quiet_run(study), error = TRUE)
})

test_that("code may change as long as nothing is saved, and a task.rds that is broken is not trusted", {
  study <- local_study()
  with_mocked_bindings(
    expect_error(quiet_run(study), "no workers"),
    start_workers = function(...) stop("no workers")
  )
  expect_length(saved_files(study), 0)
  change_study(study, "sd = n", "sd = n + 1")
  expect_identical(quiet_run(study)$status, c("done", "done"))
  expect_identical(quiet_run(study)$status, c("done", "done")) # the new code

  file <- file.path(
    project_of(study),
    "batches",
    "fake",
    "number_n2",
    "task.rds"
  )
  writeLines("broken", file)
  expect_error(quiet_run(study), "fake/number_n2: task.rds cannot be read")
})

## The task.rds files as if they were saved with an older rlang, that made other
## hashes. Packages count by their version
saved_with_older_rlang <- function(study) {
  folder <- file.path(project_of(study), "batches")
  for (file in list.files(
    folder,
    "^task",
    recursive = TRUE,
    full.names = TRUE
  )) {
    saved <- readRDS(file)
    parts <- !startsWith(names(saved$fingerprint), "package ")
    saved$fingerprint[parts] <- "another hash"
    saved$session$loadedOnly$rlang$Version <- "1.0.0"
    saved$session$otherPkgs$rlang <- NULL
    saveRDS(saved, file)
  }
}

test_that("a run and reading say once that another version of rlang can be the reason", {
  study <- local_study()
  quiet_run(study)
  saved_with_older_rlang(study)
  times <- function(text) {
    lengths(regmatches(
      text,
      gregexpr("rlang package changed from 1.0.0", text)
    ))
  }
  # in the error and the warning, and not in messages of their own
  messages <- capture_messages(
    said <- expect_error(run_simulations(study, workers = 0, budget = 1))
  )
  expect_no_match(messages, "rlang")
  expect_match(conditionMessage(said), "fake/number_n1.*fake/number_n2")
  expect_identical(times(conditionMessage(said)), 1L)
  warnings <- expect_no_message(capture_warnings(read_results(study)))
  expect_length(warnings, 1)
  expect_identical(times(warnings), 1L)
})

test_that("a change that is ignored keeps the batches, and does not have to be named again", {
  study <- local_study()
  quiet_run(study)
  before <- saved_batches(study)
  results <- read_results(study)
  change_study(study, "sd = n)", "sd = 1 * n)")
  expect_error(quiet_run(study), "name it in `ignore_changed_code`")
  expect_error(
    quiet_run(study, ignore_changed_code = "number"),
    "fake/number_n1: draw"
  )
  expect_message(
    run_simulations(
      study,
      ignore_changed_code = "draw",
      workers = 0,
      budget = 1
    ),
    "Ignored.*fake/number_n1: draw.*fake/number_n2: draw"
  ) |>
    suppressMessages()
  expect_identical(saved_batches(study), before)
  expect_no_message(quiet_run(study))
  expect_identical(expect_no_warning(read_results(study)), results)
  # the next change is another one
  change_study(study, "sd = 1 * n)", "sd = 2 * n)")
  expect_error(quiet_run(study), "fake/number_n1: draw")
})

test_that("no change is ignored when a task has another change too", {
  study <- local_study()
  quiet_run(study, stop_if_changed = "1.0")
  before <- snapshot(study)
  change_study(study, "sd = n)", "sd = 1 * n)")
  expect_error(
    quiet_run(study, ignore_changed_code = "draw", stop_if_changed = "2.0"),
    "fake/number_n1: stop_if_changed"
  )
  expect_identical(snapshot(study), before)
  expect_error(quiet_run(study, ignore_changed_code = 1), "names of changes")
  # the value itself can be ignored too, by the name of its argument
  both <- c("draw", "stop_if_changed")
  quiet_run(study, ignore_changed_code = both, stop_if_changed = "2.0")
  expect_no_error(quiet_run(study, stop_if_changed = "2.0"))
  expect_error(quiet_run(study, stop_if_changed = "3.0"), "stop_if_changed")
})
