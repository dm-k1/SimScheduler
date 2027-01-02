test_that("failed datasets do not count: others take their place, and the error is saved", {
  study <- local_study(
    "n = 1",
    "precision_measure = measure_count(6), batch = 3",
    failing("dataset %in% c(2, 7)")
  )
  progress <- quiet_run(study)
  expect_identical(progress$status, "done")
  expect_equal(progress$failed, 2)
  results <- read_results(study)
  expect_equal(results$dataset, 1:8)
  expect_equal(which(is.na(results$value)), c(2, 7))
  expect_equal(which(!is.na(results$error)), c(2, 7))
  good <- read_results(study, drop_failed = TRUE)
  expect_equal(good$dataset, c(1, 3, 4, 5, 6, 8))
  expect_match(read_batch(study, "number_n1", 1)$datasets$error[2], "no fit")
})

test_that("a task is not measured before it has its first number of successful datasets", {
  code <- paste(
    failing("dataset <= 2"),
    "
    mcse <- function(results) {
      stopifnot(nrow(results) >= 10)
      0
    }"
  )
  progress <- quiet_run(local_study(code = code))
  expect_identical(progress$status, c("done", "done"))
  expect_equal(progress$asked_for, c(10, 10))
})

test_that("a task with too many failures is set aside and the others go on", {
  study <- local_study(
    "tasks = data.frame(n = c(1, 2), .target = c(20, 4))",
    "precision_measure = measure_count(4), batch = 2",
    with_number("if (n == 1) stop('no fit\\nand more')")
  )
  progress <- quiet_run(study, max_failed_datasets = 3)
  expect_identical(
    progress$status[1],
    "set aside: too many datasets failed, 4 with max_failed_datasets = 3: no fit"
  )
  expect_identical(progress$status[2], "done")
  expect_equal(progress$failed[1], 4) # its other batches did not run
  # a task without any result can still be read
  results <- suppressWarnings(read_results(study))
  expect_identical(unique(results$n), c(1, 2))
  expect_true(all(is.na(results$value[results$n == 1])))
})

test_that("failed datasets are run again only when asked", {
  flag <- file_for_code()
  code <- failing(sprintf("dataset == 2 && !file.exists('%s')", flag))
  study <- local_study(
    "n = 1",
    "precision_measure = measure_count(4), batch = 2",
    code
  )
  quiet_run(study)
  expect_equal(
    read_results(study, drop_failed = TRUE)$dataset,
    c(1, 3, 4, 5)
  )
  # a failed dataset stays as it is, also when it would succeed now
  file.create(flag)
  before <- saved_files(study)
  quiet_run(study)
  expect_identical(saved_files(study), before)
})

test_that("results that do not fit in one table are saved, and only their group is set aside", {
  code <- with_number(
    "if (n == 1 && dataset == 3) return('text')"
  )
  study <- local_study(code = code)
  progress <- quiet_run(study)
  expect_match(progress$status[1], "set aside: .*combine")
  expect_identical(progress$status[2], "done")
  expect_length(read_batch(study, "number_n1", 1)$results, 5)
})

test_that("an estimate runs the first round, and what is lacking is remembered", {
  study <- local_study()
  progress <- quiet_run(study, mode = "estimate")
  expect_identical(progress$status, c("needs more", "needs more"))
  expect_length(saved_files(study), 4)
  expect_true(all(progress$still_needed > 0))
  expect_false(anyNA(progress$core_hours_left))
  # again: nothing more runs, and it says the same
  expect_identical(quiet_run(study, mode = "estimate"), progress)
  expect_length(saved_files(study), 4)
  whole <- local_study()
  quiet_run(whole)
  quiet_run(study)
  expect_identical(read_results(study), read_results(whole))
  finished <- quiet_run(study, mode = "estimate")
  expect_identical(finished$status, c("done", "done"))
  expect_equal(finished$core_hours_left, c(0, 0))
})

test_that("an estimate of a run that stopped says what is left, and runs nothing", {
  slow <- with_number("Sys.sleep(0.02)")
  study <- local_study(code = slow)
  quiet_run(study, mode = "estimate")
  stopped <- quiet_run(study, budget = 0.6 / 3600)
  expect_true("stopped" %in% stopped$status)
  run_so_far <- stopped$asked_for - stopped$still_needed
  before <- snapshot(study)
  left <- quiet_run(study, mode = "estimate")
  batches <- function(files) files[grepl("batch_", names(files))]
  expect_identical(batches(snapshot(study)), batches(before))
  expect_equal(left$still_needed, left$asked_for - run_so_far)
})

test_that("an estimate runs one batch of a fixed number of datasets", {
  study <- local_study(
    "tasks = data.frame(n = c(1, 2), .target = c(500, 3))",
    "precision_measure = measure_count(3), batch = 5"
  )
  progress <- quiet_run(study, mode = "estimate")
  expect_identical(progress$status, c("needs more", "done"))
  expect_equal(progress$asked_for, c(500, 3))
  expect_equal(progress$still_needed, c(495, 0))
})

test_that("in an estimate, no method starts early", {
  study <- local_compare(
    stopping = "precision_measure = measure_mcse(0.01), first_datasets = 10, batch = 5"
  )
  progress <- quiet_run(study, mode = "estimate")
  expect_identical(progress$status, c("needs more", "needs more"))
  expect_length(saved_files(study), 4)
})

## A run of local_compare() in which every task has the datasets of its first
## round
first_round_back <- function(study) {
  run <- new.env()
  run$settings <- list(only_first_round = FALSE)
  run$cores_per_worker <- 1
  run$studies <- list(opened_study(study))
  list_tasks(run)
  for (id in names(run$tasks)) {
    run$tasks[[id]]$datasets <- data.frame(
      dataset = seq_len(run$tasks[[id]]$round),
      seconds = 1,
      error = NA_character_
    )
  }
  run
}
wanted <- function(run) unname(vapply(run$tasks, `[[`, 1, "wanted"))

test_that("one method that is back asks for more early, only when it is not precise enough", {
  precision <- 1
  measured <- character()
  local_mocked_bindings(measure = function(run, tasks) {
    measured <<- c(measured, tasks[[1]]$arguments$method)
    list(precision = precision, target = 1, needed = 23)
  })
  one_back <- function() {
    run <- first_round_back(local_compare())
    run$tasks[[2]]$datasets <- run$tasks[[2]]$datasets[0, ]
    measure_saved(run)
    run
  }
  expect_equal(wanted(one_back()), c(10, 10))
  precision <- 1.1
  run <- one_back()
  expect_equal(wanted(run), c(25, 25))
  # and not again when nothing else is back
  track_tasks(run, changed = names(run$groups))
  expect_length(run$to_measure, 0)
  expect_identical(measured, c("mean", "mean"))
})

test_that("what a method asked for early does not change how many datasets there are", {
  run <- first_round_back(local_compare())
  for (id in names(run$tasks)) {
    run$tasks[[id]]$wanted <- 100 # one method alone seemed to need this
  }
  local_mocked_bindings(measure = function(run, tasks) {
    list(precision = 2, target = 1, needed = 0)
  })
  group <- names(run$groups)
  run$status[[group]]$measured_early <- "mean"
  measure_saved(run)
  expect_equal(wanted(run), c(15, 15)) # one batch more
  # in the new round, each method can be measured early again
  expect_null(run$status[[group]]$measured_early)
})

test_that("a precision that is exactly the target is enough", {
  code <- paste(
    fake_code,
    "
    exact <- function(results) if (nrow(results) == 4) 0.1 else 0"
  )
  progress <- quiet_run(local_study(
    "n = 1",
    "precision_measure = create_measure(exact)(0.1), first_datasets = 4, batch = 2",
    code
  ))
  expect_identical(progress$status, "done")
  expect_equal(progress$asked_for, 4)
})

test_that("each task has its own number of datasets that may fail, and another one keeps the batches", {
  study <- local_study(
    "tasks = list(create_task(n = 1, .max_failed_datasets = 1), create_task(n = 2))",
    "precision_measure = measure_count(6), batch = 3",
    failing("dataset %in% 2:4")
  )
  progress <- quiet_run(study)
  expect_match(progress$status[1], "2 with max_failed_datasets = 1: no fit")
  expect_identical(progress$status[2], "done")
  before <- snapshot(study)
  progress <- quiet_run(study, max_failed_datasets = 3)
  expect_identical(progress$status, c("done", "done"))
  expect_identical(snapshot(study)[names(before)][-1], before[-1])
  expect_false("max_failed" %in% names(read_results(study)))
})
