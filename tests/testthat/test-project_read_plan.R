test_that("text stays text, numbers are doubles, and blank arguments are not passed", {
  file <- write_fake_plan(
    project_of(local_study()),
    paste(
      "arg_part,arg_truth,arg_n,arg_q,target_type,target,batch",
      "a b,true,100000,,count,2,1",
      "c,true,50,0.5,count,2,1",
      sep = "\n"
    )
  )
  plan <- read_plan(file)
  expect_identical(plan$arg_truth, c("true", "true"))
  expect_identical(
    arguments_of(plan, 1),
    list(part = "a b", truth = "true", n = 100000)
  )
  expect_identical(
    plan$task,
    c("number_a-b_true_n100000", "number_c_true_n50_q0.5")
  )
})

test_that("a blank column fits with the numbers another plan has there", {
  blank <- read_plan(local_study(
    "arg_n,label_x,target_type,target,batch\n1,,count,1,1"
  ))
  filled <- read_plan(local_study(
    "arg_n,label_x,target_type,target,batch\n1,2,count,1,1"
  ))
  expect_identical(dplyr::bind_rows(blank, filled)$label_x, c(NA, 2))
})

test_that("a plan with a mistake is refused", {
  refused <- function(plan, why, ...) {
    expect_error(open_study(local_study(plan, ...)), why)
  }
  start <- "arg_n,target_type,target,batch\n"
  refused(paste0(start, "1,count,1,1\n1,count,1,1"), "same arguments")
  refused(
    paste0("label_a,", start, "x,1,count,1,1\ny,1,count,1,1"),
    "same arguments"
  )
  refused(paste0(start, "1,,1,1"), "blank")
  refused(paste0(start, "1,count,1.5,1"), "whole numbers")
  refused(paste0(start, "1,count,0,1"), "above 0")
  refused(paste0(start, "1,mcse,0.1,1"), "whole numbers") # no `first`
  refused(
    "arg_n,target_type,target,first,batch\n1,count,5,5,1",
    "`first` must be blank"
  )
  refused(
    "arg_n,target_type,target,first,batch\n1,mcsse,1,1,1",
    "needs a function `mcsse"
  )
  refused(
    "arg_n,target_type,target,first,batch\n1,mcse,1,1,1",
    "`first` must be 2 or more"
  )
  refused(
    paste0("generate,", start, "numbr,1,count,1,1"),
    "needs a function `numbr"
  )
  refused(paste0("generate,", start, ",1,count,1,1"), "blank")
  refused(paste0("label_task,", start, "1,1,count,1,1"), "called `task`")
  refused(paste0("label_n,", start, "1,1,count,1,1"), "called `n`")
  refused(
    paste0("size,", start, "1,1,count,1,1"),
    "begin with arg_ or label_: `size`"
  )
  refused(paste0("label_data,", start, "1,1,count,1,1"), "called `data`")
  refused("arg_n,target_type,target\n1,count,1", "has no column `batch`")
  refused(paste0("target,", start, "5,1,count,1,1"), "two columns `target`")
  together <- "arg_n,target_type,target,first,batch,measured_together\n"
  refused(
    paste0(together, "1,count,4,,2,a\n2,mcse,1,6,3,a"),
    "measured together need"
  )
  refused(paste0(together, "1,mcse,1,4,2,a\n2,mcse,2,6,3,a"), "together need")
})

test_that("TRUE and FALSE are passed as such", {
  plan <- create_plan(
    "number",
    "as_it_is",
    arg_big = c(TRUE, FALSE),
    target = 1
  )
  file <- withr::local_tempfile(fileext = ".csv")
  write_plan(plan, file)
  plan <- read_plan(file)
  expect_identical(arguments_of(plan, 1), list(big = TRUE))
  expect_identical(plan$task, c("number_bigTRUE", "number_bigFALSE"))
})

test_that("a plan saved by Excel, with a mark at its start, can be read", {
  plan <- local_study()
  mark <- as.raw(c(0xef, 0xbb, 0xbf))
  content <- readBin(plan, "raw", file.size(plan))
  marked <- withr::local_tempfile(fileext = ".csv")
  writeBin(c(mark, content), marked)
  expect_identical(read_plan(marked), read_plan(plan))
})

test_that("a group cannot have the name of a task outside it", {
  start <- "arg_n,target_type,target,batch,measured_together\n"
  expect_error(
    open_study(local_study(paste0(
      start,
      "1,count,1,1,number_n2\n2,count,1,1,"
    ))),
    "name of another task: number_n2"
  )
  own <- local_study(paste0(
    start,
    "1,count,1,1,number_n2\n2,count,1,1,number_n2"
  ))
  expect_length(open_study(own)$tasks, 2)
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

test_that("the results have no other column with a name that is taken", {
  row <- data.frame(
    generate = "g",
    arg_n = 5,
    arg_q = NA,
    label_size = "big",
    arg_method = "mean",
    target = 2,
    task = "t",
    id = "t/mean"
  )
  expect_setequal(
    taken_columns(row),
    c(
      "task",
      "dataset",
      "master_seed",
      "measured_together",
      "n",
      "size",
      "method"
    )
  )
})

test_that("a study can be named from its project folder and from the folder around it", {
  plan <- example_study(file.path(withr::local_tempdir(), "project"))
  project <- dirname(dirname(plan))
  dir.create(file.path(project, "t_interval")) # not taken for the study
  same <- run_one(plan, "sample_of_normal_n10", 1)
  for (folder in c(project, dirname(project))) {
    withr::with_dir(
      folder,
      expect_identical(run_one("t_interval", "sample_of_normal_n10", 1), same)
    )
  }
  withr::with_dir(
    project,
    expect_error(run_one("no_study", "a", 1), "0 plans are called")
  )
})
