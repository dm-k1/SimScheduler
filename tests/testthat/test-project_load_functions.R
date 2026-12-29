test_that("the function must take the arguments of the plan", {
  opened <- function(plan) open_study(local_study(plan))
  expect_error(
    opened("arg_m,target_type,target,batch\n1,count,1,1"),
    "has an argument `m`"
  )
  expect_error(
    opened("target_type,target,batch\ncount,1,1"),
    "no value for the argument `n`"
  )
  needs_more <- sub(
    "function(data)",
    "function(data, times)",
    fake_code,
    fixed = TRUE
  )
  expect_error(
    open_study(local_study(code = needs_more)),
    "no value for the argument `times`"
  )
  f <- function(a, b = 1, dataset) NULL
  expect_null(check_values_given(f, "a", "task"))
  expect_null(check_values_given(function(...) NULL, "a", "task"))
})

test_that("an argument of the plan is not taken for one with a longer name", {
  check <- function(fn, given) check_values_given(fn, given, "task")
  expect_error(
    check(function(data, n_draws = 100, ...) NULL, c("data", "n")),
    "use the argument `n` of the plan as `n_draws`"
  )
  # R does this only before the dots, and only when it has nothing else for it
  expect_null(check(function(data, ..., n_draws = 100) NULL, c("data", "n")))
  expect_null(check(
    function(data, n = 1, n_draws = 2, ...) NULL,
    c("data", "n")
  ))
  expect_null(check(function(n_draws, ...) NULL, c("n", "n_draws")))
})

test_that("a target function must take the results and the target", {
  code <- paste(fake_code, "\nown <- function(results) 0")
  plan <- "arg_n,target_type,target,first,batch\n1,own,1,2,1"
  expect_error(
    open_study(local_study(plan, code)),
    "own\\(\\)` must take `\\(results, target\\)`"
  )
  # a helper that is called mcse() is a mistake only when the plan has that
  # target
  helper <- paste(fake_code, "mcse <- function(x) sd(x) / sqrt(length(x))")
  expect_error(
    open_study(local_study(code = helper)),
    "give your function another name"
  )
  count <- "arg_n,target_type,target,batch\n1,count,2,2"
  expect_length(open_study(local_study(count, helper))$tasks, 1)
})

test_that("a study's own target comes before the one of this package, except for a count", {
  own <- function(results, target) NULL
  functions <- list2env(list(mcse = own, count = own, other = own))
  expect_identical(target_of("mcse", functions)$measure, own)
  expect_true(target_of("other", functions)$own)
  expect_identical(target_of("count", functions), built_in_targets$count)
  expect_identical(target_of("mcse", new.env()), built_in_targets$mcse)
})

test_that("a function gets the arguments that it takes, and with dots all but the dataset's number", {
  arguments <- list(n = 1, q = 2, dataset = 3)
  expect_identical(arguments_for(function(n, m) NULL, arguments), arguments[1])
  expect_identical(
    arguments_for(function(n, ...) NULL, arguments),
    arguments[1:2]
  )
  expect_identical(
    arguments_for(function(dataset, ...) NULL, arguments),
    arguments
  )
})
