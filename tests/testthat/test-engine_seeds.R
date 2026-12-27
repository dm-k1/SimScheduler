test_that("the seeds stay what they are: other ones change the results of every study", {
  expect_equal(dataset_seeds(0, "study", "task", 1:3), c(2101939711, 1916031228, 1469334166))
  expect_equal(analysis_seed(5, NULL, 1), 1952658053)
  expect_equal(analysis_seed(5, "t_test", 1), 1073187719)
  expect_equal(group_seed(0, "study", "study/task"), 1358804634)
  expect_equal(summary_seed(0, "study"), 2123043062)
})

test_that("a seed gives the same numbers with other generators, and leaves the random state", {
  before <- from_seed(1, c(rnorm(2), sample(10)))
  withr::local_seed(1, .rng_kind = "L'Ecuyer-CMRG", .rng_normal_kind = "Box-Muller")
  state <- .Random.seed
  expect_identical(from_seed(1, c(rnorm(2), sample(10))), before)
  expect_identical(.Random.seed, state)
})

test_that("a target function and summarise_study() do not depend on RNGkind()", {
  code <- "
    number <- function(n) rnorm(n)
    as_it_is <- function(data) list(measured = data.frame(value = data))
    drawn <- function(results, target) data.frame(precision = runif(1), target = target, needed = 0)
    summarise_study <- function(results) rnorm(1)
  "
  both <- function() {
    plan <- fake_project("arg_n,target_type,target,first,batch\n1,drawn,2,2,2", code)
    c(quiet_run(plan)$precision, summarise_plan(plan))
  }
  usual <- both()
  withr::local_seed(1, .rng_kind = "L'Ecuyer-CMRG")
  expect_identical(both(), usual)
})
