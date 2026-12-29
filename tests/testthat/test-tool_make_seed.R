test_that("a seed gives the same numbers with other generators, and leaves the random state", {
  before <- from_seed(1, c(rnorm(2), sample(10)))
  withr::local_seed(1) # a state to go back to, or the other generator stays
  withr::local_seed(
    1,
    .rng_kind = "L'Ecuyer-CMRG",
    .rng_normal_kind = "Box-Muller"
  )
  state <- .Random.seed
  expect_identical(from_seed(1, c(rnorm(2), sample(10))), before)
  expect_identical(.Random.seed, state)
})

test_that("the master seed is one that R can use", {
  expect_error(check_master_seed(1.5), "whole number")
  expect_error(check_master_seed(3e9), "at most 2147483647")
  expect_error(check_master_seed(-3e9), "at most 2147483647")
})
