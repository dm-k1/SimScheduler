plan_of <- function(..., tasks = create_task(...)) {
  number <- function(...) 1
  as_it_is <- function(data) NULL
  make_plan(simulation_described(
    tasks = tasks,
    generate = number,
    analyse = as_it_is,
    precision_measure = measure_count(2)
  ))
}

test_that("text stays text, numbers are doubles, and NA arguments are not passed", {
  plan <- plan_of(
    tasks = list(
      create_task(part = "a b", truth = "true", n = 100000L, q = NA),
      create_task(part = "c", truth = "true", n = 50, q = 0.5)
    )
  )
  expect_identical(
    arguments_of(plan, 1),
    list(part = "a b", truth = "true", n = 100000)
  )
  expect_identical(
    plan$setting,
    c("number_a-b_true_n100000", "number_c_true_n50_q0.5")
  )
})

test_that("TRUE and FALSE are passed as such", {
  plan <- plan_of(big = c(TRUE, FALSE))
  expect_identical(arguments_of(plan, 1), list(big = TRUE))
  expect_identical(plan$setting, c("number_bigTRUE", "number_bigFALSE"))
})

test_that("the names of tasks do not depend on how the rows are given", {
  values <- plan_of(shape = c("b", "a"), n = c(2, 10))
  table <- data.frame(shape = c("b", "b", "a", "a"), n = c(2, 10, 2, 10))
  expect_identical(plan_of(tasks = table), values)
  other <- dplyr::as_tibble(table)
  other$n <- as.integer(other$n)
  other$shape <- factor(other$shape)
  expect_identical(plan_of(tasks = other), values)
  expect_identical(
    plan_of(tasks = table[c(2, 4), ])$setting,
    c("number_b_n10", "number_a_n10")
  )
  grouped <- dplyr::group_by(table, shape)
  expect_identical(plan_of(tasks = grouped), values)
  expect_identical(class(plain_design(grouped)), "data.frame")
  # a study that varies nothing
  expect_identical(plan_of()$setting, "number")
})

test_that("tasks with a mistake are refused", {
  refused <- function(why, ...) expect_error(plan_of(...), why)
  refused("same arguments: number_n1", n = c(1, 1))
  refused(
    "same arguments",
    tasks = data.frame(.label_a = c("x", "y"), n = 1)
  )
  # on a Mac and on Windows these would share a folder
  refused("same arguments", a = c("x", "X"))
  refused("called `setting`", .label_setting = 1)
  refused("called `data`", data = 1)
  refused("[Tt]wo columns .* `n`", n = 1, .label_n = 1)
  refused("`a` has an empty text. Use `NA`", a = c("x", ""))
  refused("`n` has no value", n = numeric())
  refused("needs a name", 1)
  model <- stats::lm(dist ~ speed, datasets::cars)
  wrong <- list(y ~ x, model, mean, quote(a + b), list(y ~ x), Sys.Date())
  for (value in c(wrong, list(matrix(1:4, 2), data.frame(a = 1:2)))) {
    refused("`x` .*only be text, numbers", x = value)
  }
})

test_that("numbers in a task's name are complete", {
  expect_identical(
    plan_of(a = c(0.12345, 0.12346))$setting,
    c("number_a0.12345", "number_a0.12346")
  )
})

test_that("the results have no other column with a name that is taken", {
  row <- data.frame(
    generate = "g",
    arg_n = 5,
    arg_q = NA,
    label_size = "big",
    arg_method = "mean",
    target = 2,
    setting = "t",
    id = "t/mean"
  )
  expect_setequal(
    taken_columns(row),
    c("setting", "dataset", "master_seed", "error", "n", "size", "method")
  )
})
