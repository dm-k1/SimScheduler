test_that("batches are added to a file, by their number, and never overwritten", {
  folder <- withr::local_tempdir()
  expect_false(has_batches(folder))
  expect_length(read_batches(folder), 0)
  save_batches(list(`2` = "two", `10` = "ten"), folder)
  save_batches(list(`1` = "one"), folder)
  expect_identical(read_batches(folder), list(`1` = "one", `2` = "two", `10` = "ten"))
  expect_error(save_batches(list(`2` = "new"), folder), "has such a batch already")
  expect_identical(read_batches(folder)[["2"]], "two")
  expect_identical(list.files(folder), "batches.rds")
})

test_that("batches of an older version, a file each, are read too", {
  folder <- withr::local_tempdir()
  saveRDS("two", file.path(folder, "batch_002.rds"))
  expect_true(has_batches(folder))
  save_batches(list(`1` = "one", `3` = "three"), folder)
  expect_identical(read_batches(folder), list(`1` = "one", `2` = "two", `3` = "three"))
})

test_that("the first batch is found in a folder with brackets in its name", {
  folder <- file.path(withr::local_tempdir(), "study [v2]")
  expect_null(first_saved_batch(folder))
  save_batches(list(`1` = list(master_seed = 1)), file.path(folder, "task"))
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
