test_that("the example study runs until its targets, and gives known coverage", {
  plan <- example_study(withr::local_tempfile())
  progress <- quiet_run(plan)
  expect_identical(progress$status, rep("done", 4))
  expect_true(all(progress$precision <= 0.015))
  results <- summarise_plan(plan)
  expect_equal(results$datasets, progress$asked_for)
  normal <- results[results$shape == "normal", ]
  expect_true(all(abs(normal$coverage - 0.95) < 4 * normal$mcse))
  expect_error(example_study(dirname(dirname(plan))), "exists already")
})
