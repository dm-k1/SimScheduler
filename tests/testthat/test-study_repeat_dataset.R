test_that("one dataset can be run again, from the final table's task and dataset", {
  study <- local_study()
  quiet_run(study, seed = 3)
  table <- read.csv(file.path(
    project_of(study),
    "results",
    "per_dataset",
    "fake.csv"
  ))
  expect_equal(table$value, read_results(study)$value)
  expect_named(
    table,
    c("master_seed", "task", "dataset", "n", "value", "error")
  )
  row <- table[nrow(table) - 1, ]
  one <- run_one(study, row$task, row$dataset)
  expect_equal(one$results$value, row$value)
  expect_identical(one$data, one$results$value)
  expect_error(run_one(study, "no such", 1), "has no task \"no such\"")
})

test_that("one dataset is one: anything else is refused", {
  study <- local_study()
  for (wrong in list(1:2, 7.5, 0, "1", NA)) {
    expect_error(run_one(study, "number_n1", wrong), "one whole number")
  }
  expect_error(run_one(study, c("number_n1", "number_n2"), 1), "one task")
})

test_that("an argument whose name begins with method is not the method", {
  lines <- c(
    "number <- function(method_used) 1",
    "as_it_is <- function(data) list(measured = data.frame(value = rnorm(1)))"
  )
  value <- function(argument) {
    code <- sub("method_used", argument, lines)
    study <- local_study(
      paste0(argument, " = 'x'"),
      "datasets_needed = 1",
      code
    )
    run_one(study, "number_x", 1)$results$value
  }
  expect_identical(value("method_used"), value("used"))

  # a number, in a run in which something is still to come back
  code <- "
    number <- function(method_n) rnorm(1)
    as_it_is <- function(data) list(measured = data.frame(value = data))"
  study <- local_study(
    "method_n = 5",
    "stop_rule = mcse_of_means, target = 100, first_datasets = 4, batch = 2",
    code
  )
  expect_identical(quiet_run(study)$status, "done")
})

test_that("a batch can be read, and rerun with the same result", {
  study <- local_study()
  quiet_run(study)
  batch <- read_batch(study, "number_n2", 2)
  expect_equal(batch$datasets$dataset, 6:10)
  again <- rerun_batch(study, "number_n2", 2)
  expect_identical(again$results, batch$results)
  expect_identical(again$datasets$seed, batch$datasets$seed)
})

test_that("a batch that is not there is an error", {
  study <- local_study()
  quiet_run(study)
  expect_error(
    read_batch(study, "number_n1", 99),
    "no batch 99. There are: 1, 2"
  )
})
