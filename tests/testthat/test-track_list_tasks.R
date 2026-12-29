test_that("a run has the tasks of every study in groups, and a batch adds its datasets", {
  one <- function(group) {
    list(group = group, fns = list(), datasets = data.frame(dataset = 1))
  }
  run <- new.env()
  run$studies <- list(
    list(tasks = list(`s/a` = one("s/z"), `s/b` = one("s/b"))),
    list(tasks = list(`t/a` = one("t/a")))
  )
  list_tasks(run)
  expect_identical(
    run$groups,
    list(`s/z` = "s/a", `s/b` = "s/b", `t/a` = "t/a")
  )
  expect_identical(run$status[["s/z"]], list(state = "waiting"))
  add_datasets(run, "s/b", data.frame(dataset = 2:3))
  expect_equal(run$tasks[["s/b"]]$datasets$dataset, 1:3)
  expect_equal(run$tasks[["s/a"]]$datasets$dataset, 1)
  run$studies[[2]] <- run$studies[[1]]
  expect_error(list_tasks(run), "Two plans have the same name")
})
