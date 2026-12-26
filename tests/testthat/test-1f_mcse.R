test_that("the MCSE of a proportion is the usual one with many datasets, and never 0", {
  x <- rep(c(TRUE, FALSE), c(9500, 500))
  expect_equal(mcse_proportion(x), sqrt(0.95 * 0.05 / 10000), tolerance = 0.01)
  expect_gt(mcse_proportion(rep(1, 10)), 0.05)
  expect_error(mcse_proportion(c(TRUE, NA)), "for every dataset")
  expect_error(mcse_proportion(logical()), "for every dataset")
})

test_that("the bootstrap gives the known formulas, and leaves other random numbers alone", {
  x <- withr::with_seed(1, rnorm(400, sd = 3))
  results <- data.frame(dataset = 1:400, x)
  now <- bootstrap_mcse(results, function(results) c(mean = mean(results$x), sd = sd(results$x)))
  expect_named(now, c("mean", "sd"))
  expect_equal(now[["mean"]], sd(x) / sqrt(400), tolerance = 0.1)
  expect_equal(now[["sd"]], sd(x) / sqrt(800), tolerance = 0.15)
  set.seed(5)
  first <- bootstrap_mcse(results, function(results) mean(results$x), times = 10)
  after <- runif(1)
  set.seed(5)
  expect_identical(after, runif(1))
  expect_identical(bootstrap_mcse(results, function(results) mean(results$x), times = 10), first)
})

test_that("datasets are drawn whole, within their task, and count apart when drawn twice", {
  results <- data.frame(
    task = rep(c("a", "b"), c(6, 9)),
    dataset = c(1, 1, 2, 2, 3, 3, rep(1:3, each = 3)),
    x = 1
  )
  seen <- list()
  bootstrap_mcse(results, times = 5, function(results) {
    seen <<- c(seen, list(table(results$task, results$dataset)))
    1
  })
  for (one in seen) {
    expect_equal(unname(unclass(one)), rbind(rep(2, 3), rep(3, 3)), ignore_attr = TRUE)
  }
  expect_error(bootstrap_mcse(results, function(results) "a"), "one or more numbers")
})
