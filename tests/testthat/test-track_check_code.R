test_that("changed code stops the run before anything runs or is overwritten", {
  plan <- local_study()
  quiet_run(plan, extra = "1.0")
  before <- snapshot(plan)
  stops <- function(why, ...) {
    expect_error(quiet_run(plan, ...), why)
    expect_identical(snapshot(plan), before)
  }
  stops("fake/number_n1: extra", extra = "2.0")
  # a function that number() calls
  write_code(
    project_of(plan),
    sub("sd = n", "sd = n + 1", fake_code, fixed = TRUE)
  )
  stops("fake/number_n2: draw", extra = "1.0")
  # the measuring function, a comment and the target do not change saved batches
  write_code(
    project_of(plan),
    paste(
      fake_code,
      "# comment\nmcse <- function(results, target) data.frame(precision = 0, target, needed = 0)"
    )
  )
  write_fake_plan(project_of(plan), sub("0.4", "0.3", fake_plan))
  expect_identical(quiet_run(plan, extra = "1.0")$status, c("done", "done"))
  expect_identical(snapshot(plan), before)
})

test_that("it says which tasks changed and what to do, also when a name has braces", {
  plan <- local_study(name = "fake {n}")
  quiet_run(plan, mode = "estimate")
  write_code(
    project_of(plan),
    sub("sd = n", "sd = n + 1", fake_code, fixed = TRUE),
    "fake {n}"
  )
  expect_snapshot(quiet_run(plan), error = TRUE)
})

test_that("code may change as long as nothing is saved, and a task.rds that is broken is not trusted", {
  plan <- local_study()
  with_mocked_bindings(
    expect_error(quiet_run(plan), "no workers"),
    start_workers = function(...) stop("no workers")
  )
  expect_length(saved_files(plan), 0)
  write_code(
    project_of(plan),
    sub("sd = n", "sd = n + 1", fake_code, fixed = TRUE)
  )
  expect_identical(quiet_run(plan)$status, c("done", "done"))
  expect_identical(quiet_run(plan)$status, c("done", "done")) # the new code

  file <- file.path(
    project_of(plan),
    "batches",
    "fake",
    "number_n2",
    "task.rds"
  )
  writeLines("broken", file)
  expect_error(quiet_run(plan), "fake/number_n2: task.rds cannot be read")
})

## The task.rds files as if they were saved with an older rlang, that made other
## hashes. Packages count by their version
saved_with_older_rlang <- function(plan) {
  folder <- file.path(project_of(plan), "batches")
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
  plan <- local_study()
  quiet_run(plan)
  saved_with_older_rlang(plan)
  times <- function(text) {
    lengths(regmatches(
      text,
      gregexpr("rlang package changed from 1.0.0", text)
    ))
  }
  # in the error and the warning, and not in messages of their own
  said <- expect_no_message(expect_error(
    run_plans(plan, workers = 0, budget = 1)
  ))
  expect_match(conditionMessage(said), "fake/number_n1.*fake/number_n2")
  expect_identical(times(conditionMessage(said)), 1L)
  warnings <- expect_no_message(capture_warnings(read_results(plan)))
  expect_length(warnings, 1)
  expect_identical(times(warnings), 1L)
})
