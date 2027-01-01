test_that("a task that is opened starts with the first round, whatever is saved", {
  study <- local_study()
  progress <- quiet_run(study)
  expect_true(all(progress$asked_for > 10))
  tasks <- open_study(study)$tasks
  expect_equal(unname(vapply(tasks, `[[`, 1, "wanted")), c(10, 10))
  expect_equal(
    unname(vapply(tasks, function(task) nrow(task$datasets), 1L)),
    progress$asked_for
  )
})

test_that("batches with seeds that were made in another way are read, but not continued", {
  study <- local_study()
  quiet_run(study)
  results <- read_results(study)
  folder <- file.path(project_of(study), "batches")
  for (file in list.files(
    folder,
    "^batches.rds",
    recursive = TRUE,
    full.names = TRUE
  )) {
    batches <- readRDS(file)
    expect_identical(batches[[1]]$seeds_made_with, "md5, alphabetical")
    # what 0.4.0 saved
    older <- function(batch) {
      utils::modifyList(batch, list(seeds_made_with = "md5"))
    }
    saveRDS(lapply(batches, older), file)
  }
  before <- snapshot(study)
  expect_error(quiet_run(study), "older SimScheduler")
  expect_error(rerun_datasets(study, "number_n1", 1), "older SimScheduler")
  expect_identical(read_results(study), results)
  expect_s3_class(summarise_results(study), "data.frame")
  expect_identical(snapshot(study), before)
})

test_that("the master seed is that of the saved batches", {
  expect_equal(same_master_seed(NULL, NULL, "folder"), 0)
  expect_equal(same_master_seed(NULL, 3, "folder"), 3)
  study <- local_study()
  quiet_run(study, seed = 1, mode = "estimate")
  before <- snapshot(study)
  expect_error(quiet_run(study, seed = 2), "master seed 1, not 2")
  expect_identical(snapshot(study), before)
})
