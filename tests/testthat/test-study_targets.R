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

test_that("an MCSE is measured for every column with numbers, apart from the others", {
  results <- data.frame(
    task = "t",
    dataset = 1:20,
    covered = TRUE,
    value = 1:20
  )
  now <- mcse_of_means(results, c("covered", "value"))
  mcse <- c(mcse_proportion(rep(TRUE, 20)), sd(1:20) / sqrt(20))
  expect_equal(now, mcse)
  expect_error(mcse_of_means(results, "task"), "no column with numbers")
  expect_error(
    mcse_of_means(rbind(results, results), "value"),
    "several numbers for one mean"
  )
  # 1 and 0 are TRUE and FALSE
  results$covered <- as.numeric(results$covered)
  expect_equal(mcse_of_means(results, c("covered", "value")), now)
  results$value[3] <- NA
  expect_error(
    mcse_of_means(results, "value"),
    "missing .* in the column `value`"
  )
})

test_that("a row with a missing label is measured too, and labels are not mixed up", {
  results <- data.frame(
    task = "a",
    dataset = rep(1:50, each = 3),
    term = rep(c("x", NA, "NA"), 50),
    value = rep(c(0.5, 1, 10), 50) * rep(c(-1, 1), each = 3, length.out = 150)
  )
  now <- mcse_of_means(results, c("term", "value"))
  sds <- vapply(c(0.5, 1, 10), function(x) sd(rep(c(-x, x), 25)), 1)
  expect_equal(sort(now), sds / sqrt(50))
  # "a.b" with "c", and "a" with "b.c"
  results <- data.frame(
    task = "a",
    dataset = 1,
    x = c("a.b", "a"),
    y = c("c", "b.c"),
    value = 1:2
  )
  expect_equal(length(mcse_of_means(results, c("x", "y", "value"))), 2)
})

test_that("a fixed number starts with all its datasets and is not measured", {
  row <- data.frame(target = 30, batch = 7, first = 4)
  part <- function(...) target_of(stopping_rule(..., batch = 1))
  count <- part(NULL, "x", NULL, NULL, needed = 30)
  expect_equal(c(count$starts_with(row), count$first_round(row)), c(30, 7))
  expect_equal(count$first_round(data.frame(target = 5, batch = 7)), 5)
  expect_false(count$measured)
  mcse <- part(mcse_of_means, "x", 1, 4, needed = needed_for_mcse)
  expect_equal(c(mcse$starts_with(row), mcse$first_round(row)), c(4, 4))
  expect_true(mcse$measured)
  expect_false(mcse$own)
  own <- part(function(a) NULL, "x", 1, 4, needed = needed_for_mcse)
  expect_true(own$own)
})
