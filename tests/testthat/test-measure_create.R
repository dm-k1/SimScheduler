test_that("a measure has a name, a number and its functions", {
  mcse <- SimScheduler::measure_mcse(0.1)
  expect_identical(mcse$name, "measure_mcse")
  expect_identical(mcse$precision, mcse_of_means)
  expect_identical(mcse$needed, needed_for_mcse)
  expect_null(measure_count(500)$precision)
  measure_median <- create_measure(function(results) 1)
  own <- measure_median(0.2)
  expect_identical(c(own$name, own$target), c("measure_median", "0.2"))
  expect_output(print(own), "Until measure_median\\(\\) is at most 0.2")
  expect_output(print(measure_count(500)), "Until 500 datasets each")
  expect_output(print(measure_median), "call it with a target")
})

test_that("the parts of a measure are checked", {
  for (wrong in list(1.5, 0, NA_real_, numeric(), "5")) {
    expect_error(measure_count(wrong), "`datasets` must be whole numbers")
  }
  expect_error(measure_mcse(0), "`target` must be above 0")
  expect_error(measure_mcse(c(1, 2)), "one number.*\\.target")
  expect_error(create_measure("own"), "`precision` must be a function")
  expect_error(create_measure(function() 1), "`precision` must be a function")
  expect_error(create_measure(function(results, limit) 1), "must be a function")
  expect_type(create_measure(function(results, target) 1), "closure")
  expect_type(create_measure(function(x, limit = 1, ...) 1), "closure")
  two <- function(mcse_now, mcse_target) 1
  expect_error(create_measure(mean, two), "`needed` must be a function")
  expect_type(create_measure(mean, function(...) 1), "closure")
})

test_that("a name of SimScheduler is not for a measure of your own", {
  f <- function(n) 1
  measure_mcse <- create_measure(mean)
  expect_error(
    create_plan(generate = f, precision_measure = measure_mcse(1)),
    "cannot be called"
  )
})

test_that("a fixed number starts with all its datasets and is not measured", {
  row <- data.frame(target = 30, batch = 7, first = 4)
  count <- target_of(measure_count(30))
  expect_equal(c(count$starts_with(row), count$first_round(row)), c(30, 7))
  expect_equal(count$first_round(data.frame(target = 5, batch = 7)), 5)
  expect_false(count$measured)
  mcse <- target_of(measure_mcse(1))
  expect_equal(c(mcse$starts_with(row), mcse$first_round(row)), c(4, 4))
  expect_true(mcse$measured)
  expect_false(mcse$own)
  expect_true(target_of(create_measure(mean)(1))$own)
})
