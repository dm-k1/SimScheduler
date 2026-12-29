test_that("a results table with random numbers in it is the same every time", {
  code <- paste(
    fake_code,
    "\nsummarise_study <- function(results) mean(sample(results$value, 5))"
  )
  plan <- local_study(code = code)
  quiet_run(plan)
  expect_identical(summarise_plan(plan), summarise_plan(plan))
})

test_that("it says so when a study has no function for its tables", {
  code <- sub("summarise_study", "other_name", fake_code)
  expect_error(
    summarise_plan(local_study(code = code)),
    "no function `summarise_study"
  )
})

test_that("a missing value is a blank cell in the final table", {
  code <- "
    number <- function(n) 1
    as_it_is <- function(data) {
      list(measured = data.frame(value = data), other = data.frame(note = NA, text = 'a'))
    }"
  plan <- local_study("arg_n,target_type,target,batch\n1,count,1,1", code)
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
  plan <- local_study()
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
  plan <- local_study(code = paste(fake_code, wrong))
  good <- local_study(name = "good")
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
  plan <- local_study(code = sub("summarise_study", "other_name", fake_code))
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
  for (plan in list(local_study(), local_compare())) {
    asked <- quiet_run(plan)$asked_for
    results <- expect_no_warning(read_results(plan))
    expect_equal(nrow(results), sum(asked))
    expect_equal(results$value, saved_table(plan)$value)
  }
})

test_that("a study that was stopped is read with a warning, and goes on from there", {
  whole <- local_study()
  quiet_run(whole)
  plan <- local_study()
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
  plan <- local_study()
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
  plan <- local_study()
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
  plan <- local_study("arg_n,target_type,target,batch\n1,count,1,1", code)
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
  plan <- local_study("arg_n,target_type,target,batch\n1,count,100,1", code)
  progress <- quiet_run(plan)
  expect_match(progress$status, "max_failed = 5: The results have a column `n`")
  expect_equal(progress$failed, 6)
})

test_that("a label that is new does not replace a result, and the other way around", {
  plan <- local_study()
  quiet_run(plan)
  both <- sub("target\n1", "target,label_value\n1", fake_plan, fixed = TRUE)
  both <- sub("0.2\n", "0.2,a\n", sub("0.4", "0.4,b", both), fixed = TRUE)
  write_fake_plan(project_of(plan), both)
  expect_error(
    suppressWarnings(read_results(plan)),
    "a column `value`, but that comes from the plan"
  )
})

changed_code <- sub("sd = n", "sd = n + 1", fake_code, fixed = TRUE)

test_that("results of old code are given with a warning, also when they are saved", {
  plan <- local_study()
  quiet_run(plan, extra = "1.0")
  results <- expect_no_warning(read_results(plan)) # `extra` is not known here
  before <- snapshot(plan)
  write_code(project_of(plan), changed_code)
  for (read in list(read_results, summarise_plan, save_results)) {
    expect_warning(read(plan), "other code.*fake/number_n1: draw")
  }
  expect_identical(suppressWarnings(read_results(plan)), results)
  expect_identical(snapshot(plan), before)

  write_code(project_of(plan), fake_code)
  expect_no_warning(read_results(plan))
})

test_that("reading says so when it cannot tell which code the results are of", {
  plan <- local_study()
  quiet_run(plan)
  tasks <- file.path(
    project_of(plan),
    "batches",
    "fake",
    c("number_n1", "number_n2")
  )
  writeLines("broken", file.path(tasks[1], "task.rds"))
  expect_warning(read_results(plan), "number_n1: task.rds cannot be read")
  # deleted on purpose, to keep the batches after a harmless change
  unlink(file.path(tasks, "task.rds"))
  expect_no_warning(read_results(plan))
  expect_false(any(file.exists(file.path(tasks, "task.rds"))))
  # the next run saves the code as it is now, to compare with later
  quiet_run(plan)
  write_code(project_of(plan), changed_code)
  expect_error(quiet_run(plan), "fake/number_n1: draw")
})

test_that("a run that is not done says that the files in results/ are older", {
  plan <- local_study()
  expect_no_warning(quiet_run(plan, mode = "estimate"))
  quiet_run(plan)
  write_fake_plan(project_of(plan), sub("0.4", "0.1", fake_plan))
  older <- "fake: not done.*results. are still .*earlier run"
  expect_warning(quiet_run(plan, mode = "estimate"), older)
  expect_warning(quiet_run(plan, budget = 0), older)
  expect_no_warning(quiet_run(plan))
})

test_that("a run that refuses changed code says what the files in results/ are", {
  plan <- local_study()
  quiet_run(plan, mode = "estimate")
  write_code(project_of(plan), changed_code)
  said <- expect_error(quiet_run(plan))
  expect_no_match(conditionMessage(said), "old code")
  write_code(project_of(plan), fake_code)
  quiet_run(plan)
  write_code(project_of(plan), changed_code)
  other <- local_study(name = "other")
  quiet_run(other)
  said <- conditionMessage(expect_error(quiet_run(plan, other)))
  expect_match(said, "files in .*results. are of the old code")
  expect_no_match(said, basename(project_of(other)))
})

test_that("datasets without rows in `measured` are counted, and not silently left out", {
  code <- sub(
    "as_it_is <- function(data) list(measured = data.frame(value = data))",
    "as_it_is <- function(data, dataset, n) {
      list(measured = data.frame(value = data)[n == 1 && dataset > 2, , drop = FALSE])
    }",
    fake_code,
    fixed = TRUE
  )
  plan <- local_study(
    "arg_n,target_type,target,batch\n1,count,5,5\n2,count,3,3",
    code
  )
  empty <- "5 datasets gave no rows.*fake/number_n1: 2.*fake/number_n2: 3"
  expect_warning(progress <- quiet_run(plan), empty)
  expect_identical(progress$status, c("done", "done"))
  expect_warning(results <- read_results(plan), empty)
  expect_equal(results$dataset, 3:5)
  # those that have not run yet are not counted
  write_fake_plan(
    project_of(plan),
    "arg_n,target_type,target,batch\n1,count,9,5"
  )
  warnings <- capture_warnings(read_results(plan))
  expect_match(warnings[2], "2 datasets gave no rows")
  expect_warning(
    quiet_run(plan, mode = "smoke", workers = 0),
    "gave no rows in `measured`"
  )
  expect_no_warning(quiet_run(local_study()))
})
