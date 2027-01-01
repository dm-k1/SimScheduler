test_that("the MCSE of a proportion is the usual one with many datasets, and never 0", {
  x <- rep(c(TRUE, FALSE), c(9500, 500))
  expect_equal(mcse_proportion(x), sqrt(0.95 * 0.05 / 10000), tolerance = 0.01)
  expect_gt(mcse_proportion(rep(1, 10)), 0.05)
  expect_error(mcse_proportion(c(TRUE, NA)), "for every dataset")
  expect_error(mcse_proportion(logical()), "for every dataset")
})

test_that("the MCSE of a mean is that of a proportion when there is only 0 and 1", {
  expect_equal(mcse_of_mean(c(0, 1, 1)), mcse_proportion(c(0, 1, 1)))
  expect_equal(mcse_of_mean(c(0, 1, 2)), 1 / sqrt(3))
})

test_that("half the MCSE takes four times the datasets, and the answer is the total", {
  expect_equal(needed_for_mcse(0.10, 0.05, datasets_now = 50), 200)
  expect_equal(needed_for_mcse(c(0.3, 0.1), 0.1, c(10, 10)), c(90, 10))
  expect_equal(needed_for_mcse(0.11, 0.1, 10), 13) # whole datasets
})

test_that("a rounding error does not add a dataset", {
  expect_equal(needed_for_mcse(0.07, 0.01, 1), 49)
})

test_that("an MCSE is measured for one column with one number per dataset", {
  results <- data.frame(
    task = "t",
    dataset = 1:20,
    covered = TRUE,
    value = 1:20
  )
  expect_equal(mcse_of_means(results, "value"), sd(1:20) / sqrt(20))
  expect_equal(
    mcse_of_means(results, "covered"),
    mcse_proportion(rep(TRUE, 20))
  )
  # 1 and 0 are TRUE and FALSE
  results$covered <- as.numeric(results$covered)
  expect_equal(
    mcse_of_means(results, "covered"),
    mcse_proportion(rep(TRUE, 20))
  )
  expect_error(
    mcse_of_means(results),
    "one column.*has 2: `covered` and `value`.*create_measure"
  )
  expect_error(mcse_of_means(results, character()), "one column.*has 0")
  expect_error(mcse_of_means(results, "task"), "needs numbers")
  expect_error(
    mcse_of_means(rbind(results, results), "value"),
    "one number per dataset.*create_measure"
  )
  results$value[3] <- NA
  expect_error(
    mcse_of_means(results, "value"),
    "missing .* in the column `value`"
  )
})

test_that("every method has an MCSE of its own", {
  results <- data.frame(
    task = "a",
    method = c("y", "x"),
    dataset = rep(1:50, each = 2),
    value = rep(c(0.5, 10), 50) * rep(c(-1, 1), each = 2, length.out = 100)
  )
  sds <- vapply(c(0.5, 10), function(x) sd(rep(c(-x, x), 25)), 1)
  expect_equal(mcse_of_means(results), sds / sqrt(50))
})
