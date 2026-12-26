test_that("text stays text, numbers are doubles, and blank arguments are not passed", {
  file <- write_fake_plan(
    project_of(fake_project()),
    paste(
      "arg_part,arg_truth,arg_n,arg_q,target_type,target,batch",
      "a b,true,100000,,count,2,1",
      "c,true,50,0.5,count,2,1",
      sep = "\n"
    )
  )
  plan <- read_plan(file)
  expect_identical(plan$arg_truth, c("true", "true"))
  expect_identical(arguments_of(plan, 1), list(part = "a b", truth = "true", n = 100000))
  expect_identical(plan$task, c("number_a-b_true_n100000", "number_c_true_n50_q0.5"))
})

test_that("a blank column fits with the numbers another plan has there", {
  blank <- read_plan(fake_project("arg_n,label_x,target_type,target,batch\n1,,count,1,1"))
  filled <- read_plan(fake_project("arg_n,label_x,target_type,target,batch\n1,2,count,1,1"))
  expect_identical(dplyr::bind_rows(blank, filled)$label_x, c(NA, 2))
})

test_that("a plan with a mistake is refused", {
  refused <- function(plan, why, ...) expect_error(open_study(fake_project(plan, ...)), why)
  start <- "arg_n,target_type,target,batch\n"
  refused(paste0(start, "1,count,1,1\n1,count,1,1"), "same arguments")
  refused(paste0("label_a,", start, "x,1,count,1,1\ny,1,count,1,1"), "same arguments")
  refused(paste0(start, "1,,1,1"), "blank")
  refused(paste0(start, "1,count,1.5,1"), "whole numbers")
  refused(paste0(start, "1,count,0,1"), "above 0")
  refused(paste0(start, "1,mcse,0.1,1"), "whole numbers") # no `first`
  refused("arg_n,target_type,target,first,batch\n1,count,5,5,1", "`first` must be blank")
  refused("arg_n,target_type,target,first,batch\n1,mcsse,1,1,1", "needs a function mcsse")
  refused(paste0("generate,", start, "numbr,1,count,1,1"), "needs a function numbr")
  refused(paste0("generate,", start, ",1,count,1,1"), "blank")
  refused(paste0("label_task,", start, "1,1,count,1,1"), "called `task`")
  refused(paste0("label_n,", start, "1,1,count,1,1"), "called `n`")
  refused(paste0("size,", start, "1,1,count,1,1"), "begin with arg_ or label_: size")
  refused(paste0("label_data,", start, "1,1,count,1,1"), "called `data`")
  refused("arg_n,target_type,target\n1,count,1", "has no column batch")
  together <- "arg_n,target_type,target,first,batch,measured_together\n"
  refused(paste0(together, "1,count,4,,2,a\n2,mcse,1,6,3,a"), "measured together need")
  refused(paste0(together, "1,mcse,1,4,2,a\n2,mcse,2,6,3,a"), "together need")
})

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
})
