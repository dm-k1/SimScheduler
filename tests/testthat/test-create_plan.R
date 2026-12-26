small_plan <- function(...) {
  create_plan(
    generate = "number",
    n = c(1, 2),
    precision_measure = "mcse",
    first = 10,
    batch = 5,
    ...
  )
}

test_that("a plan has a row for every combination, and is the same after saving", {
  plan <- create_plan(
    generate = "sample_of",
    shape = c("normal", "skewed"),
    n = c(10, 50),
    precision_measure = "mcse",
    precision_target = 0.015,
    first = 100,
    batch = 50
  )
  expect_identical(paste(plan$shape, plan$n), c("normal 10", "normal 50", "skewed 10", "skewed 50"))
  file <- write_plan(plan, tempfile())
  expect_identical(readLines(file), readLines(example_study())) # the example's plan
})

test_that("plans with other columns can be put together", {
  one <- create_plan(generate = "a", n = 1, first = 2)
  two <- create_plan(generate = "b", n = 1, setting = "x, y", first = 3, batch = 1)
  file <- write_plan(dplyr::bind_rows(one, two), tempfile())
  plan <- read_plan(file)
  expect_named(plan, c("generate", "n", "setting", how_much, "task"))
  expect_identical(plan$setting, c(NA, "x, y"))
  expect_true(all(is.na(plan$sample_size_rule)))
  expect_equal(plan$batch, c(2, 1))
})

test_that("numbers are saved as people write them", {
  file <- write_plan(create_plan(generate = "a", n = c(1e5, 0.0255, NA), first = 1), tempfile())
  expect_identical(
    sub("a,(.*?),.*", "\\1", readLines(file)[-1], perl = TRUE),
    c("100000", "0.0255", "")
  )
})

test_that("a plan with a mistake is not saved", {
  file <- tempfile()
  expect_error(write_plan(create_plan(generate = "a", n = 1, first = 1.5), file), "whole numbers")
  expect_error(write_plan(data.frame(n = 1), file), "first column must be `generate`")
  expect_false(file.exists(file))
})

test_that("a data frame runs as its CSV file does, which is saved", {
  by_file <- fake_project()
  quiet_run(by_file)
  other <- fake_project("n,precision_measure,first,batch\n9,none,1,1")
  plan <- small_plan(precision_target = 0.2)
  plan$precision_target <- c(0.2, 0.4)
  study <- file.path(project_of(other), "studies", "fake.R")
  quiet_run(plan, study = study)
  expect_identical(read_results(other), read_results(by_file))
  expect_equal(read_plan(other)$n, c(1, 2))
  expect_error(quiet_run(plan), "with its R file in `study`")
  expect_error(quiet_run(plan, by_file, study = study), "runs alone")
})
