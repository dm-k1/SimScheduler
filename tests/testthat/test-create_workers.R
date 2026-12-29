test_that("workers give the same results as this process", {
  here <- fake_project()
  quiet_run(here)
  plan <- fake_project()
  progress <- quiet_run(plan, workers = 3)
  expect_identical(progress$status, c("done", "done"))
  expect_identical(read_results(plan), read_results(here))
  expect_identical(saved_files(plan), saved_files(here))
})

test_that("a batch whose worker crashed is run again; one that keeps crashing is set aside", {
  flag <- file_for_code()
  code <- with_number(sprintf(
    "once <- n == 1 && dataset == 3 && file.create('%s.new') && file.link('%s.new', '%s')
     if (once || n == 2 && dataset == 1) tools::pskill(Sys.getpid(), 9)",
    flag,
    flag,
    flag
  ))
  plan <- fake_project(
    "arg_n,target_type,target,batch\n1,count,6,2\n2,count,4,2\n3,count,4,2",
    code
  )
  progress <- suppressWarnings(quiet_run(plan, workers = 2, max_lost = 2))
  expect_identical(progress$status[c(1, 3)], c("done", "done"))
  expect_match(progress$status[2], "set aside: a batch was lost 2 times")
  expect_true(file.exists(flag))
  results <- read_results(plan) |> suppressWarnings()
  expect_equal(results$dataset[results$n == 1], 1:6)
})

test_that("workers find packages where this process does", {
  folder <- withr::local_tempdir()
  withr::local_libpaths(folder, action = "prefix")
  code <- "
    number <- function(n) .libPaths()[1]
    as_it_is <- function(data) list(measured = data.frame(folder = data))
  "
  plan <- fake_project("arg_n,target_type,target,batch\n1,count,1,1", code)
  before <- Sys.getenv("R_LIBS")
  quiet_run(plan, workers = 1)
  expect_identical(read_results(plan)$folder, .libPaths()[1])
  expect_identical(Sys.getenv("R_LIBS"), before)

  # also when a startup file sets other folders
  startup <- withr::local_tempfile(
    lines = ".libPaths(c(tempdir(), .libPaths()))"
  )
  withr::local_envvar(R_PROFILE_USER = startup)
  plan <- fake_project("arg_n,target_type,target,batch\n1,count,1,1", code)
  quiet_run(plan, workers = 1)
  expect_identical(read_results(plan)$folder, .libPaths()[1])
})

test_that("a batch that takes too long is stopped, and the other groups are finished", {
  plan <- fake_project(
    "arg_n,target_type,target,batch\n1,count,2,1\n2,count,2,2",
    with_number("if (n == 1 && dataset == 2) Sys.sleep(60)")
  )
  started <- Sys.time()
  progress <- quiet_run(plan, workers = 2, max_lost = 2, max_minutes = 0.05)
  expect_lt(as.numeric(difftime(Sys.time(), started, units = "secs")), 40)
  expect_match(
    progress$status[1],
    "lost 2 times, now: it took more than 0.05 minutes"
  )
  expect_identical(progress$status[2], "done")
  expect_equal(progress$still_needed, c(1, 0))
})

test_that("a worker has the packages that are attached here", {
  withr::local_package("tools")
  code <- "
    number <- function(n) file_ext('data.csv')
    as_it_is <- function(data) list(measured = data.frame(value = data))
  "
  plan <- fake_project("arg_n,target_type,target,batch\n1,count,1,1", code)
  expect_identical(quiet_run(plan, workers = 1)$failed, 0L)
  expect_identical(read_results(plan)$value, "csv")
})

test_that("a study may use the cores of its worker, and the session keeps its own number", {
  code <- "
    number <- function(n) getOption('mc.cores')
    as_it_is <- function(data) list(measured = data.frame(cores = data))
  "
  withr::local_options(mc.cores = 7)
  for (workers in 0:1) {
    plan <- fake_project("arg_n,target_type,target,batch\n1,count,2,1", code)
    suppressWarnings(quiet_run(plan, workers = workers, cores_per_worker = 3))
    expect_equal(read_results(plan)$cores, c(3, 3))
  }
  expect_equal(getOption("mc.cores"), 7)
})

test_that("a run can go on with another number of cores, with the same results", {
  plan <- fake_project()
  quiet_run(plan, mode = "estimate")
  suppressWarnings(progress <- quiet_run(plan, cores_per_worker = 2))
  expect_identical(progress$status, c("done", "done"))
  whole <- fake_project()
  quiet_run(whole)
  expect_identical(read_results(plan), read_results(whole))
})
