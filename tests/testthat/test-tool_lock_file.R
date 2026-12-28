test_that("one has the lock at a time, and it can be taken again after it is released", {
  file <- file.path(withr::local_tempdir(), "new", "a.lock")
  lock <- take_lock(file, "a")
  expect_true(keep_lock(file, lock))
  writeLines("of another", file)
  expect_false(keep_lock(file, lock))
  release_lock(file, lock)
  expect_true(file.exists(file)) # not ours
  unlink(file)
  expect_false(keep_lock(file, lock))
  release_lock(file, take_lock(file, "a"))
  expect_false(file.exists(file))
})
