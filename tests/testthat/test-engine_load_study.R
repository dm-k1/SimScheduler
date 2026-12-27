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

test_that("TRUE and FALSE are passed as such", {
  plan <- create_plan("number", "as_it_is", arg_big = c(TRUE, FALSE), target = 1)
  file <- tempfile(fileext = ".csv")
  write_plan(plan, file)
  plan <- read_plan(file)
  expect_identical(arguments_of(plan, 1), list(big = TRUE))
  expect_identical(plan$task, c("number_bigTRUE", "number_bigFALSE"))
})

test_that("a plan saved by Excel, with a mark at its start, can be read", {
  plan <- fake_project()
  mark <- as.raw(c(0xef, 0xbb, 0xbf))
  content <- readBin(plan, "raw", file.size(plan))
  marked <- tempfile(fileext = ".csv")
  writeBin(c(mark, content), marked)
  expect_identical(read_plan(marked), read_plan(plan))
})

test_that("a group cannot have the name of a task outside it", {
  start <- "arg_n,target_type,target,batch,measured_together\n"
  expect_error(
    open_study(fake_project(paste0(start, "1,count,1,1,number_n2\n2,count,1,1,"))),
    "name of another task: number_n2"
  )
  own <- fake_project(paste0(start, "1,count,1,1,number_n2\n2,count,1,1,number_n2"))
  expect_length(open_study(own)$tasks, 2)
})

test_that("an mcse needs two datasets before it can be measured", {
  plan <- "arg_n,target_type,target,first,batch\n1,mcse,1,1,1"
  expect_error(open_study(fake_project(plan)), "`first` must be 2 or more")
})

test_that("a helper called mcse() is not taken for a target function", {
  code <- paste(fake_code, "mcse <- function(x) sd(x) / sqrt(length(x))")
  expect_error(quiet_run(fake_project(code = code)), "give your function another name")
  count <- "arg_n,target_type,target,batch\n1,count,2,2"
  expect_identical(quiet_run(fake_project(count, code))$status, "done")
})

test_that("numbers in a task's name are complete, and names that differ in capitals are refused", {
  read <- function(...) {
    file <- withr::local_tempfile(fileext = ".csv")
    writeLines(c("generate,analyse,arg_a,target_type,target,batch", ...), file)
    read_plan(file)
  }
  expect_identical(
    read("f,g,0.12345,count,1,1", "f,g,0.12346,count,1,1")$task,
    c("f_a0.12345", "f_a0.12346")
  )
  # on a Mac and on Windows these would share a folder
  expect_error(read("f,g,x,count,1,1", "f,g,X,count,1,1"), "the same arguments")
  expect_identical(read("f,g, x ,count,1,1")$arg_a, "x")
})
