test_that("a saved batch is never overwritten", {
  file <- file.path(tempfile(), "batch_001.rds")
  save_batch("old", file)
  expect_error(save_batch("new", file), "exists already")
  expect_identical(readRDS(file), "old")
})
