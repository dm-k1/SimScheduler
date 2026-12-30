test_that("only a study of which every task is done gets its results, also in an estimate", {
  # the first round is enough for one, and not for the other
  done <- local_study(
    "n = 1",
    "stop_rule = mcse, target = 100, first_datasets = 10, batch = 5",
    name = "done"
  )
  more <- local_study(
    "n = 1",
    "stop_rule = mcse, target = 0.01, first_datasets = 10, batch = 5",
    name = "more"
  )
  progress <- suppressMessages(
    run_simulations(done, more, mode = "estimate", workers = 0, budget = 1)
  )
  expect_identical(progress$status, c("done", "needs more"))
  expect_true(file.exists(file.path(
    project_of(done),
    "results",
    "tables",
    "done",
    "table.csv"
  )))
  expect_false(dir.exists(file.path(project_of(more), "results")))
})
