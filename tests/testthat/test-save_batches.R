## A run with one task, and a batch of it that is back
one_task <- function(folder) {
  run <- new.env()
  run$seed <- 3
  run$tasks <- list(a = list(folder = folder))
  run$to_save <- list()
  run$saved <- list()
  run
}
back <- function(number, error = NA, on_their_way = "a") {
  list(
    batch = list(task = "a", number = number),
    result = list(datasets = data.frame(dataset = number, error = error)),
    on_their_way = on_their_way
  )
}

test_that("a file is not written again and again while more of the round is on its way", {
  folder <- withr::local_tempdir()
  run <- one_task(folder)
  saved <- function() names(read_batches(folder))
  now <- save_batches(run, back(1))
  expect_equal(now$a$dataset, 1)
  expect_identical(read_batches(folder)[["1"]]$master_seed, 3)
  expect_length(save_batches(run, back(2)), 0)
  save_batches(run, back(3))
  expect_identical(saved(), "1")
  # not written for a while
  run$saved$a$at <- Sys.time() - 6
  now <- save_batches(run, list(on_their_way = "a"))
  expect_equal(now$a$dataset, 2:3)
  expect_identical(saved(), c("1", "2", "3"))
  # a file that took 2 seconds waits longer
  run$saved$a <- list(at = Sys.time() - 30, took = 2)
  save_batches(run, back(4))
  expect_length(saved(), 3)
  save_all(run)
  expect_length(saved(), 4)
  expect_length(run$to_save, 0)
})

test_that("the last batch of a round is saved at once, and so is all that waited", {
  run <- one_task(withr::local_tempdir())
  save_batches(run, back(1))
  expect_length(save_batches(run, back(2)), 0)
  now <- save_batches(run, back(3, on_their_way = "another"))
  expect_equal(now$a$dataset, 2:3)
})

test_that("a dataset that failed is saved at once: its task may have to stop", {
  run <- one_task(withr::local_tempdir())
  save_batches(run, back(1))
  expect_length(save_batches(run, back(2)), 0)
  expect_equal(save_batches(run, back(3, error = "no fit"))$a$dataset, 2:3)

  progress <- quiet_run(
    local_study(
      "n = 1",
      "precision_measure = measure_count(30), batch = 1",
      failing("dataset > 2")
    ),
    max_failed_datasets = 3
  )
  expect_match(progress$status, "set aside: too many datasets failed")
  expect_equal(progress$failed, 4)
})

test_that("only what is in the file counts, for every task, and so is measured", {
  measured <- 0
  wrong <- character()
  original <- measure
  # an expectation in here would be caught as an error of the target function
  local_mocked_bindings(measure = function(run, tasks) {
    measured <<- measured + 1
    for (task in run$tasks) {
      in_file <- unlist(lapply(read_batches(task$folder), function(one) {
        one$datasets$dataset
      }))
      if (!setequal(task$datasets$dataset, in_file)) wrong <<- c(wrong, task$id)
    }
    if (any(lengths(lapply(tasks, datasets_missing, run$tasks)) > 0)) {
      wrong <<- c(wrong, "not complete")
    }
    original(run, tasks)
  })
  # results of the second task wait while the slow last batch of the first one
  # runs
  study <- local_study(
    "tasks = data.frame(n = c(1, 2), .first_datasets = c(5, 60))",
    "precision_measure = measure_own(100), batch = 1",
    with_number("if (n == 1) Sys.sleep(0.15)")
  )
  quiet_run(study, workers = 2)
  quiet_run(local_compare(), workers = 2)
  expect_gt(measured, 3)
  expect_identical(wrong, character())
})

test_that("what is back is saved when a run stops with an error", {
  # only the first batch is saved at once: more of the round is on its way
  study <- local_study(
    "n = 1",
    "precision_measure = measure_count(10), batch = 1"
  )
  calls <- 0
  original <- run_batches
  local_mocked_bindings(run_batches = function(run) {
    calls <<- calls + 1
    if (calls == 4) {
      stop("stopped here")
    }
    original(run)
  })
  expect_error(quiet_run(study), "stopped here")
  expect_length(saved_files(study), 3)
})

test_that("a run stops as soon as another one has taken over, and saves nothing more", {
  study <- local_study(
    "n = 1",
    "precision_measure = measure_count(4), batch = 1"
  )
  file <- gsub("\\", "/", lock_file(given_of(study)), fixed = TRUE)
  take_over <- sprintf(
    "if (dataset == 2) writeLines('of another run', '%s')",
    file
  )
  change_study(
    study,
    "number <- function(n) {",
    paste("number <- function(n, dataset) {", take_over)
  )
  expect_error(quiet_run(study), "another one has taken over")
  expect_length(saved_files(study), 1)
  expect_identical(readLines(file), "of another run")
})
