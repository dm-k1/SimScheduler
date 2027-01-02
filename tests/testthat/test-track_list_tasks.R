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
})

## A task of the design's row generate_n5 with a label, that must have `wanted`
## datasets, and a batch of it. Its results say which dataset they are of
task_with <- function(wanted, failed = numeric(), id = "s/a", methods = id) {
  datasets <- 1:6
  list(
    row = data.frame(
      generate = "generate",
      arg_n = 5,
      arg_q = NA,
      label_size = "small",
      setting = "generate_n5"
    ),
    taken = c("dataset", "n", "size"),
    wanted = wanted,
    same_datasets = methods,
    datasets = data.frame(
      dataset = datasets,
      error = ifelse(datasets %in% failed, "no fit", NA)
    )
  )
}
batch_of <- function(datasets, ...) {
  list(results = data.frame(value = 10 * datasets, dataset = datasets, ...))
}

test_that("a task uses the first datasets that did not fail, with any method", {
  used <- function(task) datasets_used(task, list(`s/a` = task))
  expect_equal(used(task_with(3)), 1:3)
  expect_equal(used(task_with(3, failed = c(2, 4))), c(1, 3, 5))
  expect_equal(used(task_with(0)), integer())
  # more than there are: 7 and 8 are missing
  task <- task_with(7, failed = 1)
  expect_equal(used(task), 2:8)
  expect_equal(datasets_missing(task, list(`s/a` = task)), 7:8)

  both <- c("s/a", "s/b")
  tasks <- list(
    `s/a` = task_with(3, failed = 1, methods = both),
    `s/b` = task_with(3, failed = 3, methods = both),
    `s/c` = task_with(3, failed = 2, id = "s/c")
  )
  expect_equal(datasets_used(tasks[["s/a"]], tasks), c(2, 4, 5))
  expect_equal(datasets_used(tasks[["s/b"]], tasks), c(2, 4, 5))
  expect_equal(datasets_used(tasks[["s/c"]], tasks), c(1, 3, 4))

  # 3 failed with the other method, and must run with this one all the same
  tasks[["s/a"]]$datasets <- tasks[["s/a"]]$datasets[1:2, ]
  expect_equal(datasets_missing(tasks[["s/a"]], tasks), 3:5)
  # a dataset after the last one does not count as failed
  tasks[["s/b"]]$datasets$error[6] <- "no fit"
  expect_equal(failed_so_far(tasks[["s/b"]], tasks), 3)
})

test_that("the results of a task are those of the datasets it uses, in order, with its row", {
  task <- task_with(3, failed = 2)
  results <- function(...) results_of_task(task, list(`s/a` = task), list(...))
  expect_equal(
    results(batch_of(4:6), batch_of(c(3, 1))),
    data.frame(
      value = c(10, 30, 40),
      dataset = c(1, 3, 4),
      n = 5,
      q = NA,
      size = "small",
      setting = "generate_n5"
    )
  )
  expect_null(results())
})

test_that("a column of the results never replaces a value of the design", {
  task <- task_with(2)
  results <- function(...) {
    results_of_task(task, list(`s/a` = task), list(batch_of(1:2, ...)))
  }
  expect_error(results(n = 99), "a column `n`, .* another name")
  expect_error(results(size = "small"), "a column `size`")
  # where the design has no value, the results may have one
  expect_equal(results(q = 1:2)$q, 1:2)
})
