test_that("the function must take the arguments of the plan", {
  opened <- function(plan) open_study(fake_project(plan))
  expect_error(opened("arg_m,target_type,target,batch\n1,count,1,1"), "has an argument m")
  expect_error(opened("target_type,target,batch\ncount,1,1"), "no value for the argument n")
  f <- function(a, b = 1, dataset) NULL
  expect_null(check_arguments(f, "a", "task"))
  expect_null(check_arguments(function(...) NULL, "a", "task"))
})

test_that("a target function must take the results and the target", {
  code <- paste(fake_code, "\nown <- function(results) 0")
  plan <- "arg_n,target_type,target,first,batch\n1,own,1,2,1"
  expect_error(open_study(fake_project(plan, code)), "own\\(\\) must take \\(results, target\\)")
  # a helper that is called mcse() is a mistake only when the plan has that target
  helper <- paste(fake_code, "mcse <- function(x) sd(x) / sqrt(length(x))")
  expect_error(open_study(fake_project(code = helper)), "give your function another name")
  count <- "arg_n,target_type,target,batch\n1,count,2,2"
  expect_length(open_study(fake_project(count, helper))$tasks, 1)
})
