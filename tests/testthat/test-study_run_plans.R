test_that("a task runs until its MCSE is at most the target, and not further", {
  plan <- fake_project()
  progress <- quiet_run(plan)
  expect_identical(progress$status, c("done", "done"))
  expect_true(all(progress$precision <= progress$target))
  expect_true(all(progress$asked_for > 10))
  results <- read_results(plan)
  expect_equal(as.vector(table(results$n)), progress$asked_for)
  # it was still short with the datasets it had first
  first <- results$value[results$n == 1 & results$dataset <= 10]
  expect_gt(sd(first) / sqrt(10), 0.2)
  expect_equal(nrow(summarise_plan(plan)), 2)
  written <- read.csv(file.path(project_of(plan), "progress", "fake.csv"))
  expect_equal(written$asked_for, progress$asked_for)
  # and once more: nothing is left to do
  before <- snapshot(plan)
  quiet_run(plan)
  expect_identical(snapshot(plan), before)
})

test_that("a count gets exactly its datasets and is not measured", {
  code <- sub(
    "mcse <- function(results, target) {",
    "mcse <- function(results, target) {\nstop('measured')",
    fake_code,
    fixed = TRUE
  )
  plan <- fake_project("arg_n,target_type,target,batch\n1,count,7,3", code)
  progress <- quiet_run(plan)
  expect_identical(progress$status, "done")
  expect_equal(progress$asked_for, 7)
  expect_length(saved_files(plan), 3)
})

test_that("rows have the arguments and labels, which are not saved with the batches", {
  plan <- fake_project("arg_n,label_size,target_type,first,batch,target\n1,big,mcse,4,2,100")
  quiet_run(plan)
  expect_identical(read_results(plan)$size, rep("big", 4))
  expect_named(read_batch(plan, "number_n1", 1)$results, c("value", "dataset"))
})

test_that("a target function decides how many more, and at least one batch is added", {
  withr::local_options(asked = NULL)
  own_target <- function(needed) {
    code <- paste0(
      fake_code,
      "
      own <- function(results, target) {
        options(asked = c(getOption('asked'), nrow(results)))
        data.frame(precision = 1 / nrow(results), target, needed = ",
      needed,
      ")
      }"
    )
    quiet_run(fake_project("arg_n,target_type,target,first,batch\n1,own,0.041,10,5", code))
  }
  expect_equal(own_target("1 / target")$asked_for, 25)
  expect_equal(getOption("asked"), c(10, 25)) # at once: 24.4, in whole batches
  options(asked = NULL)
  expect_equal(own_target("0")$asked_for, 25)
  expect_equal(getOption("asked"), c(10, 15, 20, 25)) # one batch at a time
})

test_that("the results do not depend on the batch size or on the other rows", {
  one <- fake_project("arg_n,target_type,target,batch\n1,count,7,7")
  other <- fake_project("arg_n,target_type,target,batch\n5,count,2,1\n1,count,7,2")
  quiet_run(one)
  quiet_run(other)
  results <- read_results(other)
  expect_equal(results$value[results$n == 1], read_results(one)$value)
})

test_that("the order in which batches come back, lost batches and stops change nothing", {
  code <- failing("dataset %in% c(2, 11)")
  results <- paste0(
    "arg_n,target_type,first,batch,target,measured_together\n",
    "1,mcse,10,5,0.25,a\n2,mcse,6,4,0.25,a"
  )
  whole <- fake_project(results, code)
  quiet_run(whole)

  # three batches at the same time, back in any order; some are lost, some runs stop
  start <- start_workers
  local_mocked_bindings(
    start_workers = function(workers, ...) {
      here <- start(0)
      out <- list()
      list(
        size = 3,
        stop = function() NULL,
        start = function(batch) out[[length(out) + 1]] <<- batch,
        next_back = function() {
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
          here$next_back()
        }
      )
    }
  )
  halts <- 0
  for (trial in 1:8) {
    set.seed(trial)
    plan <- fake_project(results, code)
    for (attempt in 1:100) {
      progress <- try(quiet_run(plan, max_lost = 100), silent = TRUE)
      if (!inherits(progress, "try-error")) {
        break
      }
      halts <- halts + 1
    }
    expect_identical(progress$status, c("done", "done"))
    expect_identical(read_results(plan), read_results(whole))
  }
  expect_gt(halts, 8)
})

test_that("a group whose last batches come back during a budget stop is still measured", {
  plan <- fake_project("arg_n,target_type,first,batch,target\n1,mcse,4,4,100")
  slow <- sub("rnorm(1, sd = n)", "{ Sys.sleep(0.02); rnorm(1, sd = n) }", fake_code, fixed = TRUE)
  write_code(project_of(plan), slow)
  expect_identical(quiet_run(plan, budget = 0.01 / 3600)$status, "done")
})

test_that("an estimate runs the first round, and what is lacking is remembered", {
  plan <- fake_project()
  progress <- quiet_run(plan, mode = "estimate")
  expect_identical(progress$status, c("needs more", "needs more"))
  expect_length(saved_files(plan), 4)
  expect_true(all(progress$still_needed > 0))
  expect_false(anyNA(progress$core_hours_left))
  # again: nothing more runs, and it says the same
  expect_identical(quiet_run(plan, mode = "estimate"), progress)
  expect_length(saved_files(plan), 4)
  whole <- fake_project()
  quiet_run(whole)
  quiet_run(plan)
  expect_identical(read_results(plan), read_results(whole))
  finished <- quiet_run(plan, mode = "estimate")
  expect_identical(finished$status, c("done", "done"))
  expect_equal(finished$core_hours_left, c(0, 0))
})

test_that("an estimate of a run that stopped says what is left, and runs nothing", {
  slow <- with_number("Sys.sleep(0.02)")
  plan <- fake_project(code = slow)
  quiet_run(plan, mode = "estimate")
  stopped <- quiet_run(plan, budget = 0.6 / 3600)
  expect_true("stopped" %in% stopped$status)
  run_so_far <- stopped$asked_for - stopped$still_needed
  before <- snapshot(plan)
  left <- quiet_run(plan, mode = "estimate")
  batches <- function(files) files[grepl("batch_", names(files))]
  expect_identical(batches(snapshot(plan)), batches(before))
  expect_equal(left$still_needed, left$asked_for - run_so_far)
})

test_that("an estimate runs one batch of a fixed number of datasets", {
  plan <- fake_project("arg_n,target_type,target,batch\n1,count,500,5\n2,count,3,5")
  progress <- quiet_run(plan, mode = "estimate")
  expect_identical(progress$status, c("needs more", "done"))
  expect_equal(progress$asked_for, c(500, 3))
  expect_equal(progress$still_needed, c(495, 0))
})

test_that("an estimate goes on when the whole run is over the budget, not when it is itself", {
  plan <- fake_project(
    "arg_n,target_type,target,batch\n1,count,5000,2\n2,count,5000,2",
    with_number("Sys.sleep(0.02)")
  )
  expect_message(
    progress <- run_plans(plan, mode = "estimate", workers = 0, budget = 5 / 3600),
    "This is an estimate"
  )
  expect_identical(progress$status, c("needs more", "needs more"))
  expect_gt(sum(progress$core_hours_left), 5 / 3600)
  plan <- fake_project(code = with_number("Sys.sleep(0.02)"))
  expect_identical(quiet_run(plan, mode = "estimate", budget = 0)$status[2], "stopped")
})

test_that("over its budget the run stops, keeps its batches, and goes on with a larger one", {
  code <- sub("rnorm(1, sd = n)", "{ Sys.sleep(0.02); rnorm(1, sd = n) }", fake_code, fixed = TRUE)
  plan <- fake_project(code = code)
  progress <- quiet_run(plan, budget = 0.1 / 3600)
  expect_identical(progress$status, c("stopped", "stopped"))
  expect_gt(length(saved_files(plan)), 0)
  before <- saved_files(plan)
  quiet_run(plan, budget = 0)
  expect_identical(saved_files(plan), before)
  expect_identical(quiet_run(plan)$status, c("done", "done"))
  whole <- fake_project()
  quiet_run(whole)
  expect_identical(read_results(plan), read_results(whole))
})

test_that("two plans share a run, and must have different names", {
  plans <- c(fake_project(name = "a"), fake_project(name = "b"))
  progress <- quiet_run(plans)
  expect_identical(progress$study, c("a", "a", "b", "b"))
  expect_true(all(progress$status == "done"))
  expect_error(quiet_run(rep(plans[1], 2)), "same name")
})

test_that("another master seed gives other numbers, in the study's own seeds too", {
  code <- sub(
    "{\n  draw(n)",
    "{\n  digest::digest2int('a name', seed = master_seed) + draw(n)",
    fake_code,
    fixed = TRUE
  )
  values <- function(seed) {
    plan <- fake_project(code = code)
    quiet_run(plan, seed = seed)
    expect_identical(read_batch(plan, "number_n1", 1)$master_seed, seed)
    rerun <- rerun_batch(plan, "number_n1", 1)$results
    expect_identical(rerun, read_batch(plan, "number_n1", 1)$results)
    rerun$value
  }
  expect_identical(values(7), values(7))
  own <- function(seed) digest::digest2int("a name", seed = seed)
  expect_gt(max(abs(values(7) - values(8) - (own(7L) - own(8L)))), 0) # SimScheduler's differ
  expect_gt(abs(mean(values(7)) - mean(values(8))), 1000) # and the study's
})

test_that("after a change of target, only what the new one needs is run", {
  with_target <- function(target) {
    paste0("arg_n,target_type,first,batch,target\n1,mcse,10,5,", target)
  }
  loose <- fake_project(with_target(0.3))
  quiet_run(loose)
  strict <- fake_project(with_target(0.1))
  quiet_run(strict)

  plan <- fake_project(with_target(0.1))
  asked <- quiet_run(plan, mode = "estimate")$asked_for
  write_fake_plan(project_of(plan), with_target(0.3))
  expect_equal(suppressWarnings(nrow(read_results(plan))), 10) # reading changes nothing
  expect_lt(quiet_run(plan)$asked_for, asked)
  expect_identical(read_results(plan), read_results(loose))

  write_fake_plan(project_of(plan), with_target(0.1))
  expect_identical(nrow(read_results(plan)), nrow(read_results(loose)))
  quiet_run(plan)
  expect_identical(read_results(plan), read_results(strict))
})

test_that("wrong settings and misspelled arguments are refused before anything runs", {
  plan <- fake_project()
  refused <- function(why, ..., workers = 0, budget = 1) {
    expect_error(run_plans(plan, ..., workers = workers, budget = budget), why)
  }
  for (wrong in list(-1, 1.5, "a", NA, 1:2, Inf, NULL)) {
    refused("`workers` must be a whole number", workers = wrong)
  }
  for (wrong in list(-1, "1", NA, NULL)) {
    refused("`budget` must be one number", budget = wrong)
  }
  refused("`cores_per_batch` must be", cores_per_batch = 0)
  refused("`max_failed` must be", max_failed = NA)
  refused("`max_lost` must be", max_lost = 0)
  refused("`max_minutes` must be", max_minutes = 0)
  refused("`retry_failed` must be TRUE or FALSE", retry_failed = NA)
  refused("`mode` must be one of \"full\"", mode = "quick")
  refused("`mode` must be one of", mode = NULL)
  refused("`replace` is only for", replace = list(draw = function(n) 1))
  refused("`replace` is only for", mode = "smoke", replace = list(draw = function(n) 1))
  refused("`datasets` is only for", datasets = 4)
  refused("`datasets` is only for", mode = "estimate", datasets = 10)
  refused("no argument `max_minute`", max_minute = 1)
  expect_error(run_plans(plan, worker = 1, budget = 1), "no argument `worker`")
  expect_error(run_plans(workers = 0, budget = 1), "at least one plan")
  expect_length(saved_files(plan), 0)
  progress <- quiet_run(plan, budget = Inf, max_failed = Inf, max_lost = Inf)
  expect_identical(progress$status, c("done", "done"))
})

test_that("a run stops when what it expects is over the budget, not only what it spent", {
  code <- with_number("Sys.sleep(0.02)")
  plan <- fake_project("arg_n,target_type,target,batch\n1,count,500,1", code)
  progress <- quiet_run(plan, budget = 2 / 3600) # it needs 10 seconds
  expect_identical(progress$status, "stopped")
  expect_lt(progress$core_hours, 1 / 3600)
})
