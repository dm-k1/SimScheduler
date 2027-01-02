test_that("a results table with random numbers in it is the same every time", {
  code <- paste(
    fake_code,
    "\nsummarise_study <- function(results) mean(sample(results$value, 5))"
  )
  study <- local_study(code = code)
  quiet_run(study)
  expect_identical(summarise_results(study), summarise_results(study))
})

test_that("it says so when a study has no function for its tables", {
  code <- sub("summarise_study", "other_name", fake_code)
  expect_error(
    summarise_results(as_it_is_now(local_study(code = code))),
    "has no `summarise`"
  )
})

test_that("a missing value is a blank cell in the final table", {
  code <- "
    number <- function(n) 1
    as_it_is <- function(data) {
      list(measured = data.frame(value = data), other = data.frame(note = NA, text = 'a'))
    }"
  study <- local_study(
    "n = 1",
    "precision_measure = measure_count(1), batch = 1",
    code
  )
  quiet_run(study)
  lines <- readLines(file.path(
    project_of(study),
    "results",
    "per_dataset",
    "fake.csv"
  ))
  expect_false(any(grepl("NA", lines)))
})

tables_of <- function(study) {
  file.path(project_of(study), "results", "tables", "fake")
}

test_that("a study that is done gets its results tables as files", {
  study <- local_study()
  quiet_run(study, mode = "estimate")
  expect_false(dir.exists(tables_of(study)))
  expect_message(
    run_study(study, workers = 0, budget = 1),
    "fake: results tables in .*: table.csv"
  )
  expect_equal(
    read.csv(file.path(tables_of(study), "table.csv")),
    summarise_results(study)
  )
})

test_that("a mistake in summarise_study() keeps the results, and can be corrected", {
  wrong <- "\nsummarise_study <- function(results) stop('no such column')"
  study <- local_study(code = paste(fake_code, wrong))
  good <- local_study(name = "good")
  progress <- NULL
  expect_warning(
    progress <- quiet_run(study, good),
    "all results are saved.*no such column"
  )
  expect_identical(progress$status, rep("done", 4))
  expect_true(file.exists(file.path(
    project_of(study),
    "results",
    "per_dataset",
    "fake.csv"
  )))
  expect_true(file.exists(file.path(
    project_of(study),
    "results",
    "tables",
    "good",
    "table.csv"
  )))

  before <- snapshot(study)
  change_study(study, wrong, "")
  expect_no_warning(quiet_run(study))
  expect_identical(list.files(tables_of(study)), "table.csv")
  expect_identical(snapshot(study), before)
})

test_that("a study without `summarise` has no tables, and that is fine", {
  study <- local_study(code = sub("summarise_study", "other_name", fake_code))
  expect_no_warning(quiet_run(study))
  expect_identical(
    list.files(file.path(project_of(study), "results")),
    c("per_dataset", "versions")
  )
})

saved_table <- function(study) {
  read.csv(file.path(project_of(study), "results", "per_dataset", "fake.csv"))
}

test_that("reading gives the datasets that the run used", {
  for (study in list(local_study(), local_compare())) {
    asked <- quiet_run(study)$asked_for
    results <- expect_no_warning(read_results(study))
    expect_equal(nrow(results), sum(asked))
    expect_equal(results$value, saved_table(study)$value)
  }
})

test_that("a study that was stopped is read with a warning, and goes on from there", {
  whole <- local_study()
  quiet_run(whole)
  study <- local_study()
  quiet_run(study, mode = "estimate")
  expect_warning(
    some <- read_results(study),
    "2 tasks do not have all their datasets"
  )
  expect_equal(as.vector(table(some$n)), c(10, 10))
  quiet_run(study)
  expect_identical(read_results(study), read_results(whole))
})

test_that("after a change of the target, reading follows the study as it is now", {
  study <- local_study()
  asked <- quiet_run(study)$asked_for
  change_study(study, "c(0.15, 0.3)", "c(2, 4)")
  as_it_is_now(study)
  expect_equal(as.vector(table(read_results(study)$n)), c(10, 10))
  change_study(study, "c(2, 4)", "c(0.05, 0.1)")
  as_it_is_now(study)
  expect_warning(more <- read_results(study), "do not have all their datasets")
  expect_equal(as.vector(table(more$n)), asked) # all there is
  change_study(study, "c(0.05, 0.1)", "c(0.15, 0.3)")
  as_it_is_now(study)
  expect_equal(as.vector(table(read_results(study)$n)), asked)
})

test_that("reading says so when a target function does not work any more", {
  study <- local_study()
  quiet_run(study)
  change_study(study, "sd(results$value)", "stop('oops')")
  warnings <- capture_warnings(read_results(study))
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
  study <- local_study(
    "n = 1",
    "precision_measure = measure_count(1), batch = 1",
    code
  )
  quiet_run(study)
  expect_named(
    saved_table(study),
    c("master_seed", "setting", "dataset", "n", "first", "target", "error")
  )
})

test_that("results that have a column of the design fail before all of them have run", {
  code <- "
    number <- function(n) 1
    as_it_is <- function(data) list(measured = data.frame(n = 99))"
  study <- local_study(
    "n = 1",
    "precision_measure = measure_count(100), batch = 1",
    code
  )
  progress <- quiet_run(study)
  expect_match(
    progress$status,
    "max_failed_datasets = 5: The results have a column `n`"
  )
  expect_equal(progress$failed, 6)
})

test_that("a label that is new does not replace a result, and the other way around", {
  study <- local_study()
  quiet_run(study)
  change_study(study, "n = c(1, 2)", "n = c(1, 2), .label_value = 'a'")
  change_study(study, "c(0.15, 0.3)", "0.2")
  as_it_is_now(study)
  expect_error(
    suppressWarnings(read_results(study)),
    "a column `value`, but that comes from the plan"
  )
})

test_that("results of old code are given with a warning, also when they are saved", {
  study <- local_study()
  quiet_run(study, stop_if_changed = "1.0")
  results <- expect_no_warning(read_results(study)) # `extra` is not known here
  before <- snapshot(study)
  change_study(study, "sd = n", "sd = n + 1")
  for (read in list(read_results, summarise_results, save_results)) {
    expect_warning(read(study), "other code.*fake/number_n1: draw")
  }
  expect_identical(suppressWarnings(read_results(study)), results)
  expect_identical(snapshot(study), before)

  change_study(study, "sd = n + 1", "sd = n")
  expect_no_warning(read_results(study))
})

test_that("reading says so when it cannot tell which code the results are of", {
  study <- local_study()
  quiet_run(study)
  tasks <- file.path(
    project_of(study),
    "batches",
    "fake",
    c("number_n1", "number_n2")
  )
  writeLines("broken", file.path(tasks[1], "task.rds"))
  expect_warning(read_results(study), "number_n1: task.rds cannot be read")
  # deleted on purpose, to keep the batches after a harmless change
  unlink(file.path(tasks, "task.rds"))
  expect_no_warning(read_results(study))
  expect_false(any(file.exists(file.path(tasks, "task.rds"))))
  # the next run saves the code as it is now, to compare with later
  quiet_run(study)
  change_study(study, "sd = n", "sd = n + 1")
  expect_error(quiet_run(study), "fake/number_n1: draw")
})

test_that("a run that is not done says that the files in results/ are older", {
  study <- local_study()
  expect_no_warning(quiet_run(study, mode = "estimate"))
  quiet_run(study)
  change_study(study, "0.3", "0.1")
  older <- "fake: not done.*results. are still .*earlier run"
  expect_warning(quiet_run(study, mode = "estimate"), older)
  expect_warning(quiet_run(study, budget = 0), older)
  expect_no_warning(quiet_run(study))
})

test_that("a run that refuses changed code says what the files in results/ are", {
  study <- local_study()
  quiet_run(study, mode = "estimate")
  change_study(study, "sd = n", "sd = n + 1")
  said <- expect_error(quiet_run(study))
  expect_no_match(conditionMessage(said), "old code")
  change_study(study, "sd = n + 1", "sd = n")
  quiet_run(study)
  change_study(study, "sd = n", "sd = n + 1")
  other <- local_study(name = "other")
  quiet_run(other)
  said <- conditionMessage(expect_error(quiet_run(study, other)))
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
  study <- local_study(
    "tasks = data.frame(n = c(1, 2), .target = c(5, 3), .batch = c(5, 3))",
    "precision_measure = measure_count(5)",
    code,
    analyse = "create_analysis(as_it_is, .from_generate = 'n')"
  )
  empty <- "5 datasets gave no rows.*fake/number_n1: 2.*fake/number_n2: 3"
  expect_warning(progress <- quiet_run(study), empty)
  expect_identical(progress$status, c("done", "done"))
  expect_warning(results <- read_results(study), empty)
  expect_equal(results$dataset, 3:5)
  # those that have not run yet are not counted
  change_study(
    study,
    "n = c(1, 2), .target = c(5, 3), .batch = c(5, 3)",
    "n = 1, .target = 9, .batch = 5"
  )
  as_it_is_now(study)
  warnings <- capture_warnings(read_results(study))
  expect_match(warnings[2], "2 datasets gave no rows")
  expect_warning(
    quiet_run(study, mode = "smoke", workers = 0),
    "gave no rows in `measured`"
  )
  expect_no_warning(quiet_run(local_study()))
})
