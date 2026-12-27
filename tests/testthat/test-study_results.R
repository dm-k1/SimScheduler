test_that("there is no final table before every task is done", {
  plan <- fake_project()
  quiet_run(plan, first_round_only = TRUE)
  expect_false(dir.exists(file.path(project_of(plan), "results")))
})

test_that("a results table with random numbers in it is the same every time", {
  code <- paste(fake_code, "\nsummarise_study <- function(results) mean(sample(results$value, 5))")
  plan <- fake_project(code = code)
  quiet_run(plan)
  expect_identical(summarise_plan(plan), summarise_plan(plan))
})

test_that("it says so when a study has no function for its tables", {
  code <- sub("summarise_study", "other_name", fake_code)
  expect_error(summarise_plan(fake_project(code = code)), "no function summarise_study")
})
