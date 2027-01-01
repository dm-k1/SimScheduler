progress_files <- function(study) {
  sort(list.files(file.path(project_of(study), "progress")))
}

test_that("a run writes a table, a file about itself and what happened", {
  study <- local_study(
    "n = 1",
    "precision_measure = measure_own(0.2), first_datasets = 5, batch = 5",
    failing("dataset == 2")
  )
  quiet_run(study)
  expect_identical(
    progress_files(study),
    paste0("fake.", c("csv", "dcf", "log"))
  )
  run <- read_run(project_of(study))
  expect_identical(run$about$state, "finished")
  expect_identical(run$about$mode, "full")
  expect_identical(run$events$kind[1], "failed")
  expect_identical(run$events$count[1], "1")
  expect_match(run$events$note[1], "dataset: .*no fit")
  needs <- run$events$note[run$events$kind == "needs"]
  expect_match(needs, "^datasets? more$")
  expect_identical(utils::tail(run$events$kind, 1), "done")
  expect_identical(run$tasks$batches_back, length(saved_batches(study)))

  # a second run begins with an empty log
  quiet_run(study)
  expect_identical(read_run(project_of(study))$events$kind, "done")
})

test_that("a run that stops with an error says so", {
  study <- local_study()
  local_mocked_bindings(save_batches = function(...) stop("disk full"))
  expect_error(quiet_run(study), "disk full")
  expect_identical(read_run(project_of(study))$about$state, "stopped")
})

test_that("a run goes on when its progress cannot be written", {
  study <- local_study()
  # a file where the folder should be
  file.create(file.path(project_of(study), "progress"))
  progress <- quiet_run(study)
  expect_identical(progress$status, c("done", "done"))
})
