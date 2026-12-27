test_that("a saved batch is never overwritten", {
  file <- file.path(tempfile(), "batch_001.rds")
  save_batch("old", file)
  expect_error(save_batch("new", file), "exists already")
  expect_identical(readRDS(file), "old")
})

test_that("new batches get the first numbers that are free and not promised", {
  folder <- withr::local_tempdir()
  save_batch("one", batch_file(folder, 1))
  promised <- batch_file(folder, 3)
  expect_identical(free_files(folder, 2, promised), batch_file(folder, c(2, 4)))
})

test_that("the first batch is found in a folder with brackets in its name", {
  folder <- file.path(withr::local_tempdir(), "study [v2]")
  expect_null(first_saved_batch(folder))
  save_batch(list(master_seed = 1), batch_file(file.path(folder, "task"), 1))
  expect_identical(first_saved_batch(folder)$master_seed, 1)
})

test_that("asked_for.csv from before it had the target can be read", {
  folder <- withr::local_tempdir()
  expect_equal(nrow(read_asked_for(folder)), 0)
  writeLines(c("task,datasets", "a,25"), file.path(folder, "asked_for.csv"))
  asked <- read_asked_for(folder)
  expect_equal(asked$datasets, 25)
  expect_true(is.na(asked$target))
})
