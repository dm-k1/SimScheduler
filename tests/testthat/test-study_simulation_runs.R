test_that("a task runs until its MCSE is at most the target, and not further", {
  study <- local_study()
  progress <- quiet_run(study)
  expect_identical(progress$status, c("done", "done"))
  expect_true(all(progress$precision <= progress$target))
  expect_true(all(progress$asked_for > 10))
  results <- read_results(study)
  expect_equal(as.vector(table(results$n)), progress$asked_for)
  # it was still short with the datasets it had first
  first <- results$value[results$n == 1 & results$dataset <= 10]
  expect_gt(sd(first) / sqrt(10), 0.15)
  expect_equal(nrow(summarise_results(study)), 2)
  written <- read.csv(file.path(project_of(study), "progress", "fake.csv"))
  expect_equal(written$asked_for, progress$asked_for)
  # and once more: nothing is left to do
  before <- snapshot(study)
  quiet_run(study)
  expect_identical(snapshot(study), before)
})

test_that("a count gets exactly its datasets and is not measured", {
  local_mocked_bindings(measure = function(...) stop("a count is measured"))
  study <- local_study(
    "n = 1",
    "precision_measure = measure_count(7), batch = 3"
  )
  progress <- quiet_run(study)
  expect_identical(progress$status, "done")
  expect_equal(progress$asked_for, 7)
  expect_length(saved_files(study), 3)
})

test_that("rows have the arguments and labels, which are not saved with the batches", {
  study <- local_study(
    "n = 1, .label_size = 'big'",
    "precision_measure = measure_own(100), first_datasets = 4, batch = 2"
  )
  quiet_run(study)
  expect_identical(read_results(study)$size, rep("big", 4))
  expect_named(read_batch(study, "number_n1", 1)$results, c("value", "dataset"))
})

test_that("a target function decides how many more, and at least one batch is added", {
  withr::local_options(asked = NULL)
  own_target <- function(needed) {
    code <- paste(
      fake_code,
      "
      own <- function(results) {
        options(asked = c(getOption('asked'), nrow(results)))
        1 / nrow(results)
      }"
    )
    quiet_run(local_study(
      "n = 1",
      paste0(
        "first_datasets = 10, batch = 5, precision_measure = create_measure(",
        "own, function(now, target, datasets) ",
        needed,
        ")(0.041)"
      ),
      code
    ))
  }
  expect_equal(own_target("1 / target")$asked_for, 25)
  expect_equal(getOption("asked"), c(10, 25)) # at once: 24.4, in whole batches
  options(asked = NULL)
  expect_equal(own_target("0")$asked_for, 25)
  expect_equal(getOption("asked"), c(10, 15, 20, 25)) # one batch at a time
})

test_that("the results do not depend on the batch size or on the other rows", {
  one <- local_study("n = 1", "precision_measure = measure_count(7), batch = 7")
  other <- local_study(
    "tasks = data.frame(n = c(5, 1), .target = c(2, 7), .batch = c(1, 2))",
    "precision_measure = measure_count(2)"
  )
  quiet_run(one)
  quiet_run(other)
  results <- read_results(other)
  expect_equal(results$value[results$n == 1], read_results(one)$value)
})

test_that("the order in which batches come back, lost batches and stops change nothing", {
  code <- failing("dataset %in% c(2, 11)")
  design <- "tasks = data.frame(n = c(1, 2), .first_datasets = c(10, 6), .batch = c(5, 4))"
  stopping <- "precision_measure = measure_own(0.25)"
  whole <- local_study(design, stopping, code)
  quiet_run(whole)

  # three batches at the same time, back in any order; some are lost, some runs
  # stop
  start <- start_workers
  local_mocked_bindings(
    start_workers = function(workers, ...) {
      here <- start(0)
      out <- list()
      list(
        size = 3,
        stop = function() NULL,
        start = function(batch) out[[length(out) + 1]] <<- batch,
        next_back = function(wait) {
          if (runif(1) < 0.15) {
            stop("halted")
          }
          pick <- sample(length(out), 1)
          batch <- out[[pick]]
          out[[pick]] <<- NULL
          if (runif(1) < 0.2) {
            return(list(id = batch$id, lost = "crash"))
          }
          here$start(batch)
          here$next_back(wait)
        }
      )
    }
  )
  halts <- 0
  for (trial in 1:8) {
    withr::local_seed(trial)
    study <- local_study(design, stopping, code)
    for (attempt in 1:100) {
      progress <- try(quiet_run(study, max_batch_crashes = 100), silent = TRUE)
      if (!inherits(progress, "try-error")) {
        break
      }
      halts <- halts + 1
    }
    expect_identical(progress$status, c("done", "done"))
    expect_identical(read_results(study), read_results(whole))
  }
  expect_gt(halts, 8)
})

test_that("a group whose last batches come back during a budget stop is still measured", {
  study <- local_study(
    "n = 1",
    "precision_measure = measure_own(100), first_datasets = 4, batch = 4",
    with_number("Sys.sleep(0.02)")
  )
  expect_identical(quiet_run(study, budget = 0.01 / 3600)$status, "done")
})

test_that("with a budget of 0 nothing new starts, also when the clock says 0 seconds; NULL is no limit", {
  try_for_real <- try_dataset
  local_mocked_bindings(try_dataset = function(...) {
    one <- try_for_real(...)
    one$info$seconds <- 0
    one
  })
  study <- local_study()
  expect_length(saved_files(study), 0)
  quiet_run(study, budget = 0)
  expect_length(saved_batches(study), 0)
  expect_identical(quiet_run(study, budget = NULL)$status, c("done", "done"))
  before <- saved_batches(study)
  change_study(study, "0.3", "0.1") # needs more datasets
  progress <- suppressWarnings(quiet_run(study, budget = 0))
  expect_identical(progress$status, c("done", "stopped"))
  expect_identical(saved_batches(study), before)
})

test_that("over its budget the run stops, keeps its batches, and goes on with a larger one", {
  code <- sub(
    "rnorm(1, sd = n)",
    "{ Sys.sleep(0.02); rnorm(1, sd = n) }",
    fake_code,
    fixed = TRUE
  )
  study <- local_study(code = code)
  progress <- quiet_run(study, budget = 0.1 / 3600)
  expect_identical(progress$status, c("stopped", "stopped"))
  expect_gt(length(saved_files(study)), 0)
  before <- saved_files(study)
  quiet_run(study, budget = 0)
  expect_identical(saved_files(study), before)
  expect_identical(quiet_run(study)$status, c("done", "done"))
  whole <- local_study()
  quiet_run(whole)
  expect_identical(read_results(study), read_results(whole))
})

test_that("two studies share a run, and must have different names", {
  one <- local_study(name = "a")
  progress <- quiet_run(one, local_study(name = "b"))
  expect_identical(progress$study, c("a", "a", "b", "b"))
  expect_true(all(progress$status == "done"))
  expect_error(quiet_run(one, one), "Two plans are the study")
})

test_that("another master seed gives other numbers, in the study's own seeds too", {
  code <- sub(
    "{\n  draw(n)",
    "{\n  digest::digest2int('a name', seed = master_seed) + draw(n)",
    fake_code,
    fixed = TRUE
  )
  values <- function(seed) {
    study <- local_study(code = code)
    quiet_run(study, seed = seed)
    expect_identical(read_batch(study, "number_n1", 1)$master_seed, seed)
    batch <- read_batch(study, "number_n1", 1)
    rerun <- quiet_rerun(study, "number_n1", batch$datasets$dataset)$results
    expect_identical(rerun$value, batch$results$value)
    rerun$value
  }
  expect_identical(values(7), values(7))
  own <- function(seed) digest::digest2int("a name", seed = seed)
  # SimScheduler's differ
  expect_gt(max(abs(values(7) - values(8) - (own(7L) - own(8L)))), 0)
  expect_gt(abs(mean(values(7)) - mean(values(8))), 1000) # and the study's
})

test_that("after a change of target, only what the new one needs is run", {
  with_target <- function(target) {
    local_study(
      "n = 1",
      paste0(
        "first_datasets = 10, batch = 5, precision_measure = measure_own(",
        target,
        ")"
      ),
      env = parent.frame()
    )
  }
  loose <- with_target(0.3)
  quiet_run(loose)
  strict <- with_target(0.1)
  quiet_run(strict)

  study <- with_target(0.1)
  asked <- quiet_run(study, mode = "estimate")$asked_for
  change_study(study, "measure_own(0.1)", "measure_own(0.3)")
  as_it_is_now(study)
  # not more than there is
  expect_equal(suppressWarnings(nrow(read_results(study))), 10)
  expect_lt(quiet_run(study)$asked_for, asked)
  expect_identical(read_results(study), read_results(loose))

  change_study(study, "measure_own(0.3)", "measure_own(0.1)")
  as_it_is_now(study)
  expect_warning(some <- read_results(study), "not have all its datasets")
  expect_identical(nrow(some), nrow(read_results(loose)))
  quiet_run(study)
  expect_identical(read_results(study), read_results(strict))
})

test_that("a run stops when what it expects is over the budget, not only what it spent", {
  code <- with_number("Sys.sleep(0.02)")
  study <- local_study(
    "n = 1",
    "precision_measure = measure_count(500), batch = 1",
    code
  )
  progress <- quiet_run(study, budget = 2 / 3600) # it needs 10 seconds
  expect_identical(progress$status, "stopped")
  expect_lt(progress$core_hours, 1 / 3600)
})
