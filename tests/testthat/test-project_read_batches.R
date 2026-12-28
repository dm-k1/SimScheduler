test_that("the first batch is found in a folder with brackets in its name", {
  folder <- file.path(withr::local_tempdir(), "study [v2]")
  expect_null(first_saved_batch(folder))
  store_batches(list(`1` = list(master_seed = 1)), file.path(folder, "task"))
  expect_identical(first_saved_batch(folder)$master_seed, 1)
})
