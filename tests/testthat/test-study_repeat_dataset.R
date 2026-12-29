test_that("one dataset can be run again, from the final table's task and dataset", {
  plan <- fake_project()
  quiet_run(plan, seed = 3)
  table <- read.csv(file.path(
    project_of(plan),
    "results",
    "per_dataset",
    "fake.csv"
  ))
  expect_equal(table$value, read_results(plan)$value)
  expect_named(table, c("master_seed", "task", "dataset", "n", "value"))
  row <- table[nrow(table) - 1, ]
  one <- run_one(plan, row$task, row$dataset)
  expect_equal(one$results$value, row$value)
  expect_identical(one$data, one$results$value)
  expect_error(run_one(plan, "no such", 1), "has no task \"no such\"")
})

test_that("one dataset is one: anything else is refused", {
  plan <- fake_project()
  for (wrong in list(1:2, 7.5, 0, "1", NA)) {
    expect_error(run_one(plan, "number_n1", wrong), "one whole number")
  }
  expect_error(run_one(plan, c("number_n1", "number_n2"), 1), "one task")
})

test_that("an argument whose name begins with method is not the method", {
  study <- c(
    "number <- function(method_used) 1",
    "as_it_is <- function(data) list(measured = data.frame(value = rnorm(1)))"
  )
  value <- function(argument) {
    code <- sub("method_used", argument, study)
    plan <- paste0("arg_", argument, ",target_type,target,batch\nx,count,1,1")
    run_one(fake_project(plan, code), "number_x", 1)$results$value
  }
  expect_identical(value("method_used"), value("used"))

  # a number, in a run in which something is still to come back
  code <- "
    number <- function(method_n) rnorm(1)
    as_it_is <- function(data) list(measured = data.frame(value = data))"
  plan <- "arg_method_n,target_type,first,target,batch\n5,mcse,4,100,2"
  expect_identical(quiet_run(fake_project(plan, code))$status, "done")
})

test_that("a batch can be read, and rerun with the same result", {
  plan <- fake_project()
  quiet_run(plan)
  batch <- read_batch(plan, "number_n2", 2)
  expect_equal(batch$datasets$dataset, 6:10)
  again <- rerun_batch(plan, "number_n2", 2)
  expect_identical(again$results, batch$results)
  expect_identical(again$datasets$seed, batch$datasets$seed)
})

test_that("a batch that is not there is an error", {
  plan <- fake_project()
  quiet_run(plan)
  expect_error(
    read_batch(plan, "number_n1", 99),
    "no batch 99. There are: 1, 2"
  )
})
