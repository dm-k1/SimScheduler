test_that("the seeds stay what they are: other ones change the results of every study", {
  # when these must change, change `seeds_made_with` too
  expect_equal(dataset_seeds(0, "study", "task", 1:3), c(949923801, 994123843, 2085040967))
  expect_equal(analysis_seeds(5, NULL, 1), 1475832874)
  expect_equal(analysis_seeds(5, "t_test", 1), 130025848)
  expect_equal(group_seed(0, "study", "study/task"), 2077526895)
  expect_equal(summary_seed(0, "study"), 834093816)
})

test_that("a number gives the same seed as an integer and as a double", {
  expect_identical(dataset_seeds(1e5, "s", "t", 1e5), dataset_seeds(100000L, "s", "t", 100000L))
})

test_that("names that look alike do not share seeds", {
  # these two had 42 and 222 repeated seeds with digest2int(); by chance there are 0 or 1
  repeats <- function(...) sum(duplicated(dataset_seeds(..., 1:20000)))
  expect_lt(repeats(20, "study", "task_n10"), 5)
  expect_lt(repeats(147, "study", "coverage_n100"), 5)
})

test_that("batches with seeds that were made in another way are read, but not continued", {
  plan <- fake_project()
  quiet_run(plan)
  results <- read_results(plan)
  folder <- file.path(project_of(plan), "batches")
  for (file in list.files(folder, "^batches.rds", recursive = TRUE, full.names = TRUE)) {
    batches <- readRDS(file)
    expect_identical(batches[[1]]$seeds_made_with, "md5")
    saveRDS(lapply(batches, function(batch) batch[names(batch) != "seeds_made_with"]), file)
  }
  before <- snapshot(plan)
  expect_error(quiet_run(plan), "older SimScheduler")
  expect_error(run_one(plan, "number_n1", 1), "older SimScheduler")
  expect_error(rerun_batch(plan, "number_n1", 1), "older SimScheduler")
  expect_identical(read_results(plan), results)
  expect_s3_class(summarise_plan(plan), "data.frame")
  expect_identical(snapshot(plan), before)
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

test_that("the master seed is one that R can use, and that of the saved batches", {
  expect_error(check_master_seed(1.5), "whole number")
  expect_error(check_master_seed(3e9), "at most 2147483647")
  expect_error(check_master_seed(-3e9), "at most 2147483647")
  expect_equal(same_master_seed(NULL, NULL, "folder"), 0)
  expect_equal(same_master_seed(NULL, 3, "folder"), 3)
  plan <- fake_project()
  quiet_run(plan, seed = 1, mode = "estimate")
  before <- snapshot(plan)
  expect_error(quiet_run(plan, seed = 2), "master seed 1, not 2")
  expect_identical(snapshot(plan), before)
})
