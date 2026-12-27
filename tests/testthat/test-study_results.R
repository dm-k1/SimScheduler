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

test_that("results of tasks that are not finished come with a warning", {
  plan <- fake_project()
  quiet_run(plan, first_round_only = TRUE)
  expect_warning(read_results(plan), "2 tasks do not have all their datasets")
  quiet_run(plan)
  expect_no_warning(read_results(plan))
})

test_that("a missing value is a blank cell in the final table", {
  code <- "
    number <- function(n) 1
    as_it_is <- function(data) {
      list(measured = data.frame(value = data), other = data.frame(note = NA, text = 'a'))
    }"
  plan <- fake_project("arg_n,target_type,target,batch\n1,count,1,1", code)
  quiet_run(plan)
  lines <- readLines(file.path(project_of(plan), "results", "per_dataset", "fake.csv"))
  expect_false(any(grepl("NA", lines)))
})
