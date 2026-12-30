test_that("the seeds stay what they are: other ones change the results of every study", {
  # when these must change, change `seeds_made_with` too
  expect_equal(
    dataset_seeds(0, "study", "task", 1:3),
    c(949923801, 994123843, 2085040967)
  )
  expect_equal(analysis_seeds(5, NULL, 1), 1475832874)
  expect_equal(analysis_seeds(5, "t_test", 1), 130025848)
  expect_equal(group_seed(0, "study", "study/task"), 2077526895)
  expect_equal(summary_seed(0, "study"), 834093816)
})

test_that("a number gives the same seed as an integer and as a double", {
  expect_identical(
    dataset_seeds(1e5, "s", "t", 1e5),
    dataset_seeds(100000L, "s", "t", 100000L)
  )
})

test_that("names that look alike do not share seeds", {
  # these two had 42 and 222 repeated seeds with digest2int(); by chance there
  # are 0 or 1
  repeats <- function(...) sum(duplicated(dataset_seeds(..., 1:20000)))
  expect_lt(repeats(20, "study", "task_n10"), 5)
  expect_lt(repeats(147, "study", "coverage_n100"), 5)
})

test_that("a target function and summarise_study() do not depend on RNGkind()", {
  code <- "
    number <- function(n) rnorm(n)
    as_it_is <- function(data) list(measured = data.frame(value = data))
    drawn <- function(results) runif(1)
    summarise_study <- function(results) rnorm(1)
  "
  both <- function() {
    study <- local_study(
      "n = 1",
      "stop_rule = drawn, target = 2, first_datasets = 2, batch = 2",
      code
    )
    c(quiet_run(study)$precision, summarise_results(study))
  }
  usual <- both()
  withr::local_seed(1) # a state to go back to, or the other generator stays
  withr::local_seed(1, .rng_kind = "L'Ecuyer-CMRG")
  expect_identical(both(), usual)
})
