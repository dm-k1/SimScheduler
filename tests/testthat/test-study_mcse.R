test_that("the MCSE of a proportion is the usual one with many datasets, and never 0", {
  x <- rep(c(TRUE, FALSE), c(9500, 500))
  expect_equal(mcse_proportion(x), sqrt(0.95 * 0.05 / 10000), tolerance = 0.01)
  expect_gt(mcse_proportion(rep(1, 10)), 0.05)
  expect_error(mcse_proportion(c(TRUE, NA)), "for every dataset")
  expect_error(mcse_proportion(logical()), "for every dataset")
})

test_that("half the MCSE takes four times the datasets, and the answer is the total", {
  expect_equal(datasets_needed(0.10, 0.05, datasets_now = 50), 200)
  expect_equal(datasets_needed(c(0.3, 0.1), 0.1, c(10, 10)), c(90, 10))
  expect_equal(datasets_needed(0.11, 0.1, 10), 13) # whole datasets
})

test_that("a rounding error does not add a dataset", {
  expect_equal(datasets_needed(0.07, 0.01, 1), 49)
})
