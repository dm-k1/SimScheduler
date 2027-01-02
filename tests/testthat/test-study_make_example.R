test_that("the example study runs until its targets, and gives known coverage", {
  folder <- example_study(withr::local_tempfile())
  withr::local_dir(folder)
  study <- "plan/t_interval.csv"
  progress <- suppressMessages(simulation(study, workers = 0))
  expect_identical(progress$status, rep("done", 4))
  expect_true(all(progress$precision <= 0.015))
  results <- summarise_results(study)
  expect_equal(results$datasets, progress$asked_for)
  normal <- results[results$shape == "normal", ]
  expect_true(all(abs(normal$coverage - 0.95) < 4 * normal$mcse))
  expect_error(example_study(folder), "exists already")
})

test_that("the CSV file of the example is what its R file makes", {
  project <- example_study()
  file <- file.path(project, "plan", "t_interval.csv")
  before <- readLines(file)
  unlink(file)
  withr::local_dir(project)
  sys.source(file.path("plan", "t_interval.R"), new.env())
  expect_identical(readLines(file), before)
})
