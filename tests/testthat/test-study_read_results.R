test_that("there is no final table before every task is done", {
  plan <- fake_project()
  quiet_run(plan, mode = "estimate")
  expect_false(dir.exists(file.path(project_of(plan), "results")))
})

test_that("a results table with random numbers in it is the same every time", {
  code <- paste(
    fake_code,
    "\nsummarise_study <- function(results) mean(sample(results$value, 5))"
  )
  plan <- fake_project(code = code)
  quiet_run(plan)
  expect_identical(summarise_plan(plan), summarise_plan(plan))
})

test_that("it says so when a study has no function for its tables", {
  code <- sub("summarise_study", "other_name", fake_code)
  expect_error(
    summarise_plan(fake_project(code = code)),
    "no function `summarise_study"
  )
})

test_that("results of tasks that are not finished come with a warning", {
  plan <- fake_project()
  quiet_run(plan, mode = "estimate")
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
  lines <- readLines(file.path(
    project_of(plan),
    "results",
    "per_dataset",
    "fake.csv"
  ))
  expect_false(any(grepl("NA", lines)))
})

tables_of <- function(plan) {
  file.path(project_of(plan), "results", "tables", "fake")
}

test_that("a study that is done gets its results tables as files", {
  plan <- fake_project()
  quiet_run(plan, mode = "estimate")
  expect_false(dir.exists(tables_of(plan)))
  expect_message(
    run_plans(plan, workers = 0, budget = 1),
    "fake: results tables in .*: table.csv"
  )
  expect_equal(
    read.csv(file.path(tables_of(plan), "table.csv")),
    summarise_plan(plan)
  )
})

test_that("a mistake in summarise_study() keeps the results, and can be corrected", {
  wrong <- "\nsummarise_study <- function(results) stop('no such column')"
  plan <- fake_project(code = paste(fake_code, wrong))
  good <- fake_project(name = "good")
  progress <- NULL
  expect_warning(
    progress <- quiet_run(c(plan, good)),
    "all results are saved.*no such column"
  )
  expect_identical(progress$status, rep("done", 4))
  expect_true(file.exists(file.path(
    project_of(plan),
    "results",
    "per_dataset",
    "fake.csv"
  )))
  expect_true(file.exists(file.path(
    project_of(good),
    "results",
    "tables",
    "good",
    "table.csv"
  )))

  before <- snapshot(plan)
  write_code(project_of(plan), fake_code)
  expect_no_warning(quiet_run(plan))
  expect_identical(list.files(tables_of(plan)), "table.csv")
  expect_identical(snapshot(plan), before)
})

test_that("a study without summarise_study() has no tables, and that is fine", {
  plan <- fake_project(code = sub("summarise_study", "other_name", fake_code))
  expect_no_warning(quiet_run(plan))
  expect_identical(
    list.files(file.path(project_of(plan), "results")),
    c("per_dataset", "versions")
  )
})

saved_table <- function(plan) {
  read.csv(file.path(project_of(plan), "results", "per_dataset", "fake.csv"))
}

test_that("reading gives the datasets that the run used", {
  for (plan in list(fake_project(), compare())) {
    asked <- quiet_run(plan)$asked_for
    results <- expect_no_warning(read_results(plan))
    expect_equal(nrow(results), sum(asked))
    expect_equal(results$value, saved_table(plan)$value)
    expect_length(
      list.files(
        file.path(project_of(plan), "batches"),
        "asked_for",
        recursive = TRUE
      ),
      0
    )
  }
})

test_that("a study that was stopped is read with a warning, and goes on from there", {
  whole <- fake_project()
  quiet_run(whole)
  plan <- fake_project()
  quiet_run(plan, mode = "estimate")
  expect_warning(
    some <- read_results(plan),
    "2 tasks do not have all their datasets"
  )
  expect_equal(as.vector(table(some$n)), c(10, 10))
  quiet_run(plan)
  expect_identical(read_results(plan), read_results(whole))
})

test_that("after a change of the target, reading follows the plan as it is now", {
  plan <- fake_project()
  asked <- quiet_run(plan)$asked_for
  target <- function(first, second) {
    new <- sub(
      "0.4",
      second,
      sub("0.2", first, fake_plan, fixed = TRUE),
      fixed = TRUE
    )
    write_fake_plan(project_of(plan), new)
  }
  target("2", "4")
  expect_equal(as.vector(table(read_results(plan)$n)), c(10, 10))
  target("0.05", "0.1")
  expect_warning(more <- read_results(plan), "do not have all their datasets")
  expect_equal(as.vector(table(more$n)), asked) # all there is
  target("0.2", "0.4")
  expect_equal(as.vector(table(read_results(plan)$n)), asked)
})

test_that("reading says so when a target function does not work any more", {
  plan <- fake_project()
  quiet_run(plan)
  wrong <- "\nmcse <- function(results, target) stop('oops')"
  write_code(project_of(plan), paste(fake_code, wrong))
  warnings <- capture_warnings(read_results(plan))
  expect_match(
    warnings,
    "cannot be measured, so there may be more datasets than these. oops"
  )
})

test_that("a result with the name of a column on how much to run is in the final table", {
  code <- "
    number <- function(n) 1
    as_it_is <- function(data) {
      list(measured = data.frame(first = 3), other = data.frame(target = 4))
    }"
  plan <- fake_project("arg_n,target_type,target,batch\n1,count,1,1", code)
  quiet_run(plan)
  expect_named(
    saved_table(plan),
    c("master_seed", "task", "dataset", "n", "first", "target")
  )
})

test_that("results that have a column of the plan fail before all of them have run", {
  code <- "
    number <- function(n) 1
    as_it_is <- function(data) list(measured = data.frame(n = 99))"
  plan <- fake_project("arg_n,target_type,target,batch\n1,count,100,1", code)
  progress <- quiet_run(plan)
  expect_match(progress$status, "failed: The results have a column `n`")
  expect_equal(progress$failed, 6)
})
