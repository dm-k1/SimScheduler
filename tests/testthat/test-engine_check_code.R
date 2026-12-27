test_that("changed code stops the run before anything runs or is overwritten", {
  plan <- fake_project()
  quiet_run(plan, extra = "1.0")
  before <- snapshot(plan)
  stops <- function(why, ...) {
    expect_error(quiet_run(plan, ...), why)
    expect_identical(snapshot(plan), before)
  }
  stops("fake/number_n1: extra", extra = "2.0")
  # a function that number() calls
  write_code(project_of(plan), sub("sd = n", "sd = n + 1", fake_code, fixed = TRUE))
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
  # asked_for.csv has the new target
  batches <- function(files) files[basename(names(files)) != "asked_for.csv"]
  expect_identical(batches(snapshot(plan)), batches(before))
})
