test_that("a task that is opened starts with the first round, whatever is saved", {
  plan <- fake_project()
  progress <- quiet_run(plan)
  expect_true(all(progress$asked_for > 10))
  tasks <- open_study(plan)$tasks
  expect_equal(unname(vapply(tasks, `[[`, 1, "wanted")), c(10, 10))
  expect_equal(
    unname(vapply(tasks, function(task) nrow(task$datasets), 1L)),
    progress$asked_for
  )
})

test_that("batches with seeds that were made in another way are read, but not continued", {
  plan <- fake_project()
  quiet_run(plan)
  results <- read_results(plan)
  folder <- file.path(project_of(plan), "batches")
  for (file in list.files(
    folder,
    "^batches.rds",
    recursive = TRUE,
    full.names = TRUE
  )) {
    batches <- readRDS(file)
    expect_identical(batches[[1]]$seeds_made_with, "md5")
    saveRDS(
      lapply(batches, function(batch) batch[names(batch) != "seeds_made_with"]),
      file
    )
  }
  before <- snapshot(plan)
  expect_error(quiet_run(plan), "older SimScheduler")
  expect_error(run_one(plan, "number_n1", 1), "older SimScheduler")
  expect_error(rerun_batch(plan, "number_n1", 1), "older SimScheduler")
  expect_identical(read_results(plan), results)
  expect_s3_class(summarise_plan(plan), "data.frame")
  expect_identical(snapshot(plan), before)
})

test_that("the master seed is that of the saved batches", {
  expect_equal(same_master_seed(NULL, NULL, "folder"), 0)
  expect_equal(same_master_seed(NULL, 3, "folder"), 3)
  plan <- fake_project()
  quiet_run(plan, seed = 1, mode = "estimate")
  before <- snapshot(plan)
  expect_error(quiet_run(plan, seed = 2), "master seed 1, not 2")
  expect_identical(snapshot(plan), before)
})
