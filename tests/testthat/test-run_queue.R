test_that("failed datasets do not count: others take their place, and the error is saved", {
  plan <- fake_project(
    "arg_n,target_type,target,batch\n1,count,6,3",
    failing("dataset %in% c(2, 7)")
  )
  progress <- quiet_run(plan)
  expect_identical(progress$status, "done")
  expect_equal(progress$failed, 2)
  expect_equal(read_results(plan)$dataset, c(1, 3, 4, 5, 6, 8))
  expect_match(read_batch(plan, "number_n1", 1)$datasets$error[2], "no fit")
})

test_that("a task is not measured before it has its first number of successful datasets", {
  code <- paste(
    failing("dataset <= 2"),
    "
    mcse <- function(results, target) {
      stopifnot(nrow(results) >= 10)
      data.frame(precision = 0, target, needed = 0)
    }"
  )
  progress <- quiet_run(fake_project(code = code))
  expect_identical(progress$status, c("done", "done"))
  expect_equal(progress$asked_for, c(10, 10))
})

test_that("a task with too many failures is set aside and the others go on", {
  plan <- fake_project(
    "arg_n,target_type,target,batch\n1,count,20,2\n2,count,4,2",
    failing("n == 1")
  )
  progress <- quiet_run(plan, max_failed = 3)
  expect_identical(progress$status[1], "set aside: too many datasets failed: no fit")
  expect_identical(progress$status[2], "done")
  expect_equal(progress$failed[1], 4) # its other batches did not run
  # a task without any result can still be read
  expect_identical(unique(suppressWarnings(read_results(plan))$n), 2)
})

test_that("failed datasets are run again only when asked", {
  flag <- file_for_code()
  code <- failing(sprintf("dataset == 2 && !file.exists('%s')", flag))
  plan <- fake_project("arg_n,target_type,target,batch\n1,count,4,2", code)
  quiet_run(plan)
  expect_equal(read_results(plan)$dataset, c(1, 3, 4, 5))
  file.create(flag)
  before <- saved_files(plan)
  quiet_run(plan)
  expect_identical(saved_files(plan), before)
  expect_equal(quiet_run(plan, retry_failed = TRUE)$failed, 0)
  expect_equal(read_results(plan)$dataset, 1:4)
  expect_equal(quiet_run(plan)$failed, 0)
})

test_that("results that do not fit in one table are saved, and only their group is set aside", {
  code <- with_number(
    "if (n == 1 && dataset == 3) return('text')"
  )
  plan <- fake_project(code = code)
  progress <- quiet_run(plan)
  expect_match(progress$status[1], "set aside: .*combine")
  expect_identical(progress$status[2], "done")
  expect_length(read_batch(plan, "number_n1", 1)$results, 5)
})

test_that("a run leaves the settings of the session as they were", {
  names <- c("OMP_NUM_THREADS", "VECLIB_MAXIMUM_THREADS")
  withr::local_envvar(OMP_NUM_THREADS = "3", VECLIB_MAXIMUM_THREADS = NA)
  code <- "
    number <- function(n) Sys.getenv(c('OMP_NUM_THREADS', 'VECLIB_MAXIMUM_THREADS'))
    as_it_is <- function(data) list(measured = data.frame(omp = data[1], veclib = data[2]))
  "
  plan <- fake_project("arg_n,target_type,target,batch\n1,count,1,1", code)
  quiet_run(plan, workers = 1)
  expect_equal(unlist(read_results(plan)[c("omp", "veclib")], use.names = FALSE), c("3", "1"))
  expect_identical(Sys.getenv(names, NA, names = FALSE), c("3", NA))
})
