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
    task = c("a", "b"),
    status = c("done", "set aside: too many")
  )
  expect_error(every_task_done(run, progress), "^b: no fit$")
  run$tasks[[2]]$datasets$error <- NA_character_
  expect_error(every_task_done(run, progress), "^b: set aside: too many$")
  progress$status <- "done"
  expect_null(every_task_done(run, progress))
})
