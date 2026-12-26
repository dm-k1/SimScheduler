test_that("the example study runs until its targets, and gives known coverage", {
  plan <- example_study()
  progress <- quiet_run(plan)
  expect_identical(progress$status, rep("done", 4))
  expect_true(all(progress$precision <= 0.015))
  results <- summarise_plan(plan)
  expect_equal(results$datasets, progress$asked_for)
  normal <- results[results$shape == "normal", ]
  expect_true(all(abs(normal$coverage - 0.95) < 4 * normal$mcse))
  expect_error(example_study(dirname(dirname(plan))), "exists already")
})

test_that("a study can be named from its project folder and from the folder around it", {
  plan <- example_study(file.path(tempfile(), "project"))
  project <- dirname(dirname(plan))
  same <- run_one(plan, "t_interval_normal_n10", 1)
  for (folder in c(project, dirname(project))) {
    withr::with_dir(
      folder,
      expect_identical(run_one("t_interval", "t_interval_normal_n10", 1), same)
    )
  }
  withr::with_dir(project, expect_error(run_one("no_study", "a", 1), "0 plans are called"))
})
