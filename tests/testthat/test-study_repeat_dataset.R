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
  expect_error(run_one(plan, "no such", 1), "has no task no such")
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
