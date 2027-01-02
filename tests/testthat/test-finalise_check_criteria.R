test_that("empty results tables and numbers that are none are found, wherever they are", {
  odd <- data.frame(a = c(1, NaN, NaN), b = c(Inf, 1, -Inf), text = "NaN")
  expect_identical(
    odd_in_tables(odd),
    c(
      "the table has NaN in `a` (2 of 3 rows)",
      "the table has Inf, -Inf in `b` (2 of 3 rows)"
    )
  )
  expect_identical(
    odd_in_tables(list(
      good = data.frame(a = 1),
      bias = odd[0, ],
      list(deep = odd["a"])
    )),
    c(
      "the table bias is empty",
      "the table 3$deep has NaN in `a` (2 of 3 rows)"
    )
  )
  expect_identical(odd_in_tables(NULL), "the table is empty")
  # an empty cell can be on purpose
  expect_null(odd_in_tables(data.frame(a = c(1, NA), b = NA)))
})

test_that("the first error of a dataset says more than the status of its task", {
  run <- list(
    tasks = list(
      list(datasets = data.frame(error = NA_character_)),
      list(datasets = data.frame(error = c(NA, "no fit")))
    )
  )
  progress <- data.frame(
    setting = c("a", "b"),
    status = c("done", "set aside: too many")
  )
  expect_error(every_task_done(run, progress), "^b: no fit$")
  run$tasks[[2]]$datasets$error <- NA_character_
  expect_error(every_task_done(run, progress), "^b: set aside: too many$")
  # with methods: the one that caused it
  progress$setting <- "a"
  progress$method <- c("x", "y")
  progress$status <- c("set aside with y", "set aside: lost")
  expect_error(every_task_done(run, progress), "^a/y: set aside: lost$")
  progress$status <- "done"
  expect_null(every_task_done(run, progress))
})

test_that("a smoke test says what the first round will cost", {
  # `asked_for`: the study itself, and not its small copy
  opened <- opened_study(local_study(
    "tasks = data.frame(n = c(1, 2), .first_datasets = c(900, 300))",
    "precision_measure = measure_own(0.1)"
  ))
  run <- list(
    asked_for = list(opened$given),
    tasks = opened$tasks,
    settings = list(workers = 2),
    cores_per_worker = 4
  )
  # 900 datasets of 0.01 hours and 300 of 0.05
  progress <- data.frame(core_hours = c(0.02, 0.1), asked_for = 2)
  expect_match(
    cost_known(run, progress),
    "first round will take about 3.0 hours on 2 workers (24.0 core hours)",
    fixed = TRUE
  )
  # one setting of a task says nothing about the others
  run$asked_for <- list(given_of(local_study("n = c(1, 2)")))
  expect_null(cost_known(run, progress))
})
