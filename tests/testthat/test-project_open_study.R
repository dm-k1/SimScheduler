test_that("a task keeps the datasets it was asked for, unless the target has changed", {
  folder <- withr::local_tempdir()
  row <- list(target_type = "mcse", target = 0.1, first = 10)
  task <- list(row = row, folder = folder, target = built_in_targets$mcse)
  asked <- data.frame(datasets = 25, target_type = "mcse", target = 0.1)
  expect_equal(wanted_so_far(task, asked, to_run = TRUE), 10) # its batches were deleted
  store_batches(list(`1` = "one"), folder)
  expect_equal(wanted_so_far(task, asked, to_run = TRUE), 25)
  expect_equal(wanted_so_far(task, transform(asked, target = NA), to_run = TRUE), 25)
  other <- transform(asked, target = 0.3)
  expect_equal(wanted_so_far(task, other, to_run = TRUE), 10)
  expect_equal(wanted_so_far(task, other, to_run = FALSE), 25) # reading changes nothing
  task$row <- list(target_type = "count", target = 7)
  task$target <- built_in_targets$count
  expect_equal(wanted_so_far(task, asked, to_run = TRUE), 7)
})
