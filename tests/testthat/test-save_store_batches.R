test_that("batches are added to a file, by their number, and never overwritten", {
  folder <- withr::local_tempdir()
  expect_false(has_batches(folder))
  expect_length(read_batches(folder), 0)
  store_batches(list(`2` = "two", `10` = "ten"), folder)
  store_batches(list(`1` = "one"), folder)
  expect_identical(
    read_batches(folder),
    list(`1` = "one", `2` = "two", `10` = "ten")
  )
  expect_error(
    store_batches(list(`2` = "new"), folder),
    "has such a batch already"
  )
  expect_identical(read_batches(folder)[["2"]], "two")
  expect_identical(list.files(folder), "batches.rds")
})
