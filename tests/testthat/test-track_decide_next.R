test_that("failed datasets do not count: others take their place, and the error is saved", {
  plan <- local_study(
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
  progress <- quiet_run(local_study(code = code))
  expect_identical(progress$status, c("done", "done"))
  expect_equal(progress$asked_for, c(10, 10))
})

test_that("a task with too many failures is set aside and the others go on", {
  plan <- local_study(
    "arg_n,target_type,target,batch\n1,count,20,2\n2,count,4,2",
    with_number("if (n == 1) stop('no fit\\nand more')")
  )
  progress <- quiet_run(plan, max_failed = 3)
  expect_identical(
    progress$status[1],
    "set aside: too many datasets failed, 4 with max_failed = 3: no fit"
  )
  expect_identical(progress$status[2], "done")
  expect_equal(progress$failed[1], 4) # its other batches did not run
  # a task without any result can still be read
  expect_identical(unique(suppressWarnings(read_results(plan))$n), 2)
})

test_that("failed datasets are run again only when asked", {
  flag <- file_for_code()
  code <- failing(sprintf("dataset == 2 && !file.exists('%s')", flag))
  plan <- local_study("arg_n,target_type,target,batch\n1,count,4,2", code)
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
  plan <- local_study(code = code)
  progress <- quiet_run(plan)
  expect_match(progress$status[1], "set aside: .*combine")
  expect_identical(progress$status[2], "done")
  expect_length(read_batch(plan, "number_n1", 1)$results, 5)
})

test_that("an estimate runs the first round, and what is lacking is remembered", {
  plan <- local_study()
  progress <- quiet_run(plan, mode = "estimate")
  expect_identical(progress$status, c("needs more", "needs more"))
  expect_length(saved_files(plan), 4)
  expect_true(all(progress$still_needed > 0))
  expect_false(anyNA(progress$core_hours_left))
  # again: nothing more runs, and it says the same
  expect_identical(quiet_run(plan, mode = "estimate"), progress)
  expect_length(saved_files(plan), 4)
  whole <- local_study()
  quiet_run(whole)
  quiet_run(plan)
  expect_identical(read_results(plan), read_results(whole))
  finished <- quiet_run(plan, mode = "estimate")
  expect_identical(finished$status, c("done", "done"))
  expect_equal(finished$core_hours_left, c(0, 0))
})

test_that("an estimate of a run that stopped says what is left, and runs nothing", {
  slow <- with_number("Sys.sleep(0.02)")
  plan <- local_study(code = slow)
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
  plan <- local_study(
    "arg_n,target_type,target,batch\n1,count,500,5\n2,count,3,5"
  )
  progress <- quiet_run(plan, mode = "estimate")
  expect_identical(progress$status, c("needs more", "done"))
  expect_equal(progress$asked_for, c(500, 3))
  expect_equal(progress$still_needed, c(495, 0))
})

test_that("in an estimate, no method starts early", {
  plan <- local_compare(plan = sub("mcse,0.1", "mcse,0.01", compare_plan))
  progress <- quiet_run(plan, mode = "estimate")
  expect_identical(progress$status, c("needs more", "needs more"))
  expect_length(saved_files(plan), 4)
})

## A run of local_compare() in which every task has the datasets of its first
## round
first_round_back <- function(plan) {
  run <- new.env()
  run$settings <- list(max_failed = Inf, only_first_round = FALSE)
  run$studies <- list(open_study(plan))
  list_tasks(run)
  for (id in names(run$tasks)) {
    run$tasks[[id]]$datasets <- data.frame(
      dataset = seq_len(run$tasks[[id]]$round),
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
    next_step(run, names(run$groups))
    run
  }
  expect_equal(wanted(one_back()), c(10, 10))
  precision <- 1.1
  run <- one_back()
  expect_equal(wanted(run), c(25, 25))
  # and not again when nothing else is back
  next_step(run, names(run$groups))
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
  next_step(run, group)
  expect_equal(wanted(run), c(15, 15)) # one batch more
  # in the new round, each method can be measured early again
  expect_null(run$status[[group]]$measured_early)
})

test_that("a precision that is exactly the target is enough", {
  code <- paste(
    fake_code,
    "
    exact <- function(results, target) {
      data.frame(precision = if (nrow(results) == 4) target else 0, target, needed = 6)
    }"
  )
  progress <- quiet_run(local_study(
    "arg_n,target_type,target,first,batch\n1,exact,0.1,4,2",
    code
  ))
  expect_identical(progress$status, "done")
  expect_equal(progress$asked_for, 4)
})
