test_that("workers give the same results as this process", {
  here <- local_study()
  quiet_run(here)
  study <- local_study()
  progress <- quiet_run(study, workers = 2)
  expect_identical(progress$status, c("done", "done"))
  expect_identical(read_results(study), read_results(here))
  expect_identical(saved_files(study), saved_files(here))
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
  study <- local_study(
    "tasks = data.frame(n = c(1, 2, 3), .target = c(6, 4, 4))",
    "precision_measure = measure_count(4), batch = 2",
    code
  )
  progress <- suppressWarnings(quiet_run(
    study,
    workers = 2,
    max_batch_crashes = 2
  ))
  expect_identical(progress$status[c(1, 3)], c("done", "done"))
  expect_match(progress$status[2], "set aside: a batch was lost 2 times")
  expect_true(file.exists(flag))
  results <- read_results(study) |> suppressWarnings()
  expect_equal(results$dataset[results$n == 1], 1:6)
})

test_that("workers find packages where this process does", {
  folder <- withr::local_tempdir()
  withr::local_libpaths(folder, action = "prefix")
  code <- "
    number <- function(n) .libPaths()[1]
    as_it_is <- function(data) list(measured = data.frame(folder = data))
  "
  study <- local_study(
    "n = 1",
    "precision_measure = measure_count(1), batch = 1",
    code
  )
  before <- Sys.getenv("R_LIBS")
  quiet_run(study, workers = 1)
  expect_identical(read_results(study)$folder, .libPaths()[1])
  expect_identical(Sys.getenv("R_LIBS"), before)

  # also when a startup file sets other folders
  startup <- withr::local_tempfile(
    lines = ".libPaths(c(tempdir(), .libPaths()))"
  )
  withr::local_envvar(R_PROFILE_USER = startup)
  study <- local_study(
    "n = 1",
    "precision_measure = measure_count(1), batch = 1",
    code
  )
  quiet_run(study, workers = 1)
  expect_identical(read_results(study)$folder, .libPaths()[1])
})

test_that("what the workers print is kept, for each run in a folder of its own", {
  study <- local_study(code = with_number("cat('dataset', dataset, '\\n')"))
  quiet_run(study)
  logs <- file.path(project_of(study), "logs")
  # this process prints itself
  expect_false(dir.exists(logs))
  unlink(file.path(project_of(study), "batches"), recursive = TRUE)
  quiet_run(study, workers = 2)
  runs <- list.files(logs)
  expect_match(
    runs,
    "^[0-9]{4}-[0-9]{2}-[0-9]{2}_[0-9]{2}[.][0-9]{2}[.][0-9]{2}$"
  )
  files <- list.files(logs, recursive = TRUE, full.names = TRUE)
  expect_match(unlist(lapply(files, readLines)), "^dataset [0-9]+", all = FALSE)
})

test_that("a worker has the packages that are attached here", {
  withr::local_package("tools")
  code <- "
    number <- function(n) file_ext('data.csv')
    as_it_is <- function(data) list(measured = data.frame(value = data))
  "
  study <- local_study(
    "n = 1",
    "precision_measure = measure_count(1), batch = 1",
    code
  )
  expect_identical(quiet_run(study, workers = 1)$failed, 0L)
  expect_identical(read_results(study)$value, "csv")
})

test_that("a study may use the cores of its worker, and the session keeps its own number", {
  code <- "
    number <- function(n) getOption('mc.cores')
    as_it_is <- function(data) list(measured = data.frame(cores = data))
  "
  withr::local_options(mc.cores = 7)
  for (workers in 0:1) {
    study <- local_study(
      "n = 1",
      "precision_measure = measure_count(2), batch = 1",
      code
    )
    suppressWarnings(quiet_run(study, workers = workers, cores_per_worker = 3))
    expect_equal(read_results(study)$cores, c(3, 3))
  }
  expect_equal(getOption("mc.cores"), 7)
})

test_that("a run can go on with another number of cores, with the same results", {
  study <- local_study()
  quiet_run(study, mode = "estimate")
  suppressWarnings(progress <- quiet_run(study, cores_per_worker = 2))
  expect_identical(progress$status, c("done", "done"))
  whole <- local_study()
  quiet_run(whole)
  expect_identical(read_results(study), read_results(whole))
})

test_that("in an interactive session it waits with short sleeps, also for nothing", {
  gives <- list(NULL, NULL, "a batch")
  asked <- 0
  controller <- list(pop = function() gives[[asked <<- asked + 1]])
  expect_identical(wait_for_one(controller, 60, sleeps = TRUE), "a batch")
  expect_identical(asked, 3)
  controller <- list(pop = function() NULL)
  expect_null(wait_for_one(controller, 0.05, sleeps = TRUE))
})
