test_that("only a study of which every task is done gets its results, also in an estimate", {
  # the first round is enough for one, and not for the other
  done <- fake_project(
    "arg_n,target_type,first,batch,target\n1,mcse,10,5,100",
    name = "done"
  )
  more <- fake_project(
    "arg_n,target_type,first,batch,target\n1,mcse,10,5,0.01",
    name = "more"
  )
  progress <- suppressMessages(
    run_plans(done, more, mode = "estimate", workers = 0, budget = 1)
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
