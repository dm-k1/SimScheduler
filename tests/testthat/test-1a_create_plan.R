test_that("a plan has a row for every combination, and is the same after saving", {
  plan <- create_plan(
    function_name = "t_interval",
    arg_shape = c("normal", "skewed"),
    arg_n = c(10, 50),
    target_type = "mcse",
    target = 0.015,
    first = 100,
    batch = 50
  )
  expect_identical(
    paste(plan$arg_shape, plan$arg_n),
    c("normal 10", "normal 50", "skewed 10", "skewed 50")
  )
  file <- write_plan(plan, tempfile())
  expect_identical(readLines(file), readLines(example_study())) # the example's plan
})

test_that("plans with other columns can be put together", {
  one <- create_plan("a", arg_n = 1, target = 2)
  two <- create_plan(
    "b",
    arg_n = 1,
    label_criterion = "x, y",
    arg_x1 = 0.3,
    target_type = "mcse",
    target = 0.1,
    first = 3
  )
  file <- write_plan(dplyr::bind_rows(one, two), tempfile())
  expect_identical(
    readLines(file),
    c(
      "function_name,arg_n,arg_x1,target_type,target,first,batch,label_criterion",
      "a,1,,count,2,,2,",
      'b,1,0.3,mcse,0.1,3,3,"x, y"'
    )
  )
  plan <- read_plan(file)
  expect_identical(plan$label_criterion, c(NA, "x, y"))
  expect_identical(arguments_of(plan, 1), list(n = 1))
  expect_identical(arguments_of(plan, 2), list(n = 1, x1 = 0.3))
  expect_identical(plan$task, c("a_n1", "b_n1_x10.3"))
})

test_that("numbers are saved as people write them", {
  file <- write_plan(create_plan("a", arg_n = c(1e5, 0.0255, NA), target = 1), tempfile())
  expect_identical(
    sub("a,(.*?),.*", "\\1", readLines(file)[-1], perl = TRUE),
    c("100000", "0.0255", "")
  )
})

test_that("a plan with a mistake is not saved", {
  file <- tempfile()
  expect_error(write_plan(create_plan("a", arg_n = 1, target = 1.5), file), "whole numbers")
  expect_error(
    write_plan(create_plan("a", n = 1, target = 1), file),
    "begin with arg_ or label_: n"
  )
  expect_error(write_plan(data.frame(arg_n = 1), file), "needs a column function_name")
  expect_error(create_plan("a", 1, target = 1), "needs a name")
  expect_false(file.exists(file))
})

test_that("a data frame runs as its CSV file does, which is saved", {
  by_file <- fake_project()
  quiet_run(by_file)
  other <- fake_project("arg_n,target_type,target,batch\n9,count,1,1")
  plan <- create_plan(
    "number",
    arg_n = c(1, 2),
    target_type = "mcse",
    target = 0.2,
    first = 10,
    batch = 5
  )
  plan$target <- c(0.2, 0.4)
  study <- file.path(project_of(other), "studies", "fake.R")
  quiet_run(plan, study = study)
  expect_identical(read_results(other), read_results(by_file))
  expect_equal(read_plan(other)$arg_n, c(1, 2))
  expect_error(quiet_run(plan), "with its R file in `study`")
  expect_error(quiet_run(plan, by_file, study = study), "runs alone")
})
