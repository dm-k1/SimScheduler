test_that("a mistake in a task is found at once", {
  expect_error(create_task(n = NULL), "only be text, numbers")
  expect_error(create_task(5), "needs a name")
  expect_error(create_task(n = 1, n = 2), "given twice")
  expect_error(create_task(n = mean), "only be text, numbers")
  expect_error(create_task(n = 1, .batch = 0), "`.batch` must be whole")
  expect_error(create_task(n = 1, .target = 1:2), "`.target` must be one")
  expect_error(create_task(n = 1, .precision_measure = 1), "must be a measure")
  expect_error(
    create_task(n = 1, .precision_measure = measure_mcse(1), .target = 2),
    "and not both"
  )
  expect_output(
    print(create_task(n = 1:2, a = "x")),
    "2 settings.*n = 1, 2.*a = x"
  )
})

test_that("several values give a setting for every combination", {
  plan <- create_plan(
    generate = "f",
    tasks = list(
      create_task(a = c("x", "y"), n = 1:2, .target = 2, .label_kind = "grid"),
      create_task(n = 9, a = "x")
    ),
    precision_measure = measure_mcse(1)
  )
  expect_identical(plan$task, c(1, 1, 1, 1, 2))
  expect_identical(plan$arg_f_a, c("x", "x", "y", "y", "x"))
  expect_identical(plan$arg_f_n, c(1, 2, 1, 2, 9))
  expect_identical(plan$target, c(2, 2, 2, 2, 1))
  expect_identical(plan$label_kind, c(rep("grid", 4), NA))
  # in a table every row is a task
  table <- data.frame(n = 1:3, .label_kind = c("a", "a", "b"))
  from_table <- create_plan(
    generate = "f",
    tasks = table,
    precision_measure = measure_mcse(1)
  )
  expect_identical(from_table$task, c(1, 2, 3))
  expect_identical(from_table$label_kind, c("a", "a", "b"))
})

test_that("a name with a dot must be an option or a label", {
  expect_error(create_task(n = 1, .tagret = 2), "no option `.tagret`")
  expect_error(create_task(n = 1, label_kind = "a"), "`.label_kind`")
  expect_error(create_task(n = 1, .label_kind = c("a", "b")), "one value")
  expect_error(create_task(n = numeric()), "`n` has no value")
  # without a dot it is always the argument
  f <- function(batch, target) NULL
  plan <- create_plan(
    generate = f,
    tasks = create_task(batch = 5, target = 2, .batch = 10),
    precision_measure = measure_mcse(1)
  )
  expect_identical(plan$arg_f_batch, 5)
  expect_identical(plan$arg_f_target, 2)
  expect_identical(plan$batch, 10)
})
