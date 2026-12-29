test_that("a plan has a row for every combination, and is the same after saving", {
  plan <- create_plan(
    generate = "sample_of",
    analyse = "t_interval",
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
  file <- write_plan(plan, withr::local_tempfile())
  expect_identical(
    readLines(file),
    readLines(example_study(withr::local_tempfile()))
  ) # the example's plan
})

test_that("plans with other columns can be put together", {
  one <- create_plan("a", "z", arg_n = 1, target = 2)
  two <- create_plan(
    "b",
    "z",
    arg_n = 1,
    label_criterion = "x, y",
    arg_x1 = 0.3,
    target_type = "mcse",
    target = 0.1,
    first = 3
  )
  file <- write_plan(dplyr::bind_rows(one, two), withr::local_tempfile())
  expect_identical(
    readLines(file),
    c(
      "generate,analyse,arg_n,arg_x1,target_type,target,first,batch,label_criterion",
      "a,z,1,,count,2,,2,",
      'b,z,1,0.3,mcse,0.1,3,3,"x, y"'
    )
  )
  plan <- read_plan(file)
  expect_identical(plan$label_criterion, c(NA, "x, y"))
  expect_identical(arguments_of(plan, 1), list(n = 1))
  expect_identical(arguments_of(plan, 2), list(n = 1, x1 = 0.3))
  expect_identical(plan$task, c("a_n1", "b_n1_x10.3"))
})

test_that("numbers are saved as people write them", {
  file <- write_plan(
    create_plan("a", "z", arg_n = c(1e5, 0.0255, NA), target = 1),
    withr::local_tempfile()
  )
  expect_identical(
    sub("a,z,(.*?),.*", "\\1", readLines(file)[-1], perl = TRUE),
    c("100000", "0.0255", "")
  )
})

test_that("a plan with a mistake is not saved", {
  file <- withr::local_tempfile()
  expect_error(
    write_plan(create_plan("a", "z", arg_n = 1, target = 1.5), file),
    "whole numbers"
  )
  expect_error(
    write_plan(create_plan("a", "z", n = 1, target = 1), file),
    "begin with arg_ or label_: `n`"
  )
  expect_error(
    write_plan(data.frame(arg_n = 1), file),
    "has no column `generate`, `analyse`"
  )
  expect_error(create_plan("a", "z", 1, target = 1), "needs a name")
  expect_false(file.exists(file))
})

test_that("text is the same after saving, or it is not saved", {
  saved <- function(values) {
    file <- withr::local_tempfile()
    write_plan(create_plan("a", "z", arg_x = values, target = 1), file)
    read_plan(file)$arg_x
  }
  expect_identical(saved(factor(c("a, b", "c"))), c("a, b", "c"))
  expect_identical(saved(c("a", "", "10")), c("a", NA, "10"))
  for (changes in list(c("01", "02"), c("a", " b"), "TRUE")) {
    expect_error(saved(changes), "text in `arg_x` changes")
  }
})

test_that("a plan holds only text, numbers, TRUE and FALSE", {
  file <- withr::local_tempfile()
  model <- stats::lm(dist ~ speed, datasets::cars)
  wrong <- list(y ~ x, model, mean, quote(a + b), list(y ~ x), Sys.Date())
  for (value in wrong) {
    expect_error(
      create_plan("a", "z", arg_x = value, target = 1),
      "`arg_x` .*only text, numbers"
    )
  }
  expect_error(create_plan(mean, "z", target = 1), "`generate` .*only text")
  plan <- create_plan("a", "z", arg_x = 1:2, target = 1)
  tables <- list(matrix(1:4, 2), data.frame(a = 1:2))
  lists <- list(list(y ~ x, y ~ z), list(mean, sd), Sys.Date() + 1:2)
  for (value in c(tables, lists)) {
    plan$arg_x <- value
    expect_error(write_plan(plan, file), "`arg_x` .*only text, numbers")
  }
  expect_false(file.exists(file))
})

test_that("a data frame runs as its CSV file does, which is saved", {
  by_file <- local_study()
  other <- local_study("arg_n,target_type,target,batch\n9,count,1,1")
  plan <- create_plan(
    "number",
    "as_it_is",
    arg_n = c(1, 2),
    target_type = "mcse",
    target = 0.2,
    first = 10,
    batch = 5
  )
  plan$target <- c(0.2, 0.4)
  study <- file.path(project_of(other), "studies", "fake.R")
  quiet_run(plan, study = study)
  expect_identical(
    read_plan(other),
    read_plan(by_file)[names(read_plan(other))]
  )
  expect_setequal(read_results(other)$n, c(1, 2))
  expect_error(quiet_run(plan), "with its R file in `study`")
  expect_error(quiet_run(plan, by_file, study = study), "runs alone")
})
