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

test_that("an estimate says per study what is left", {
  plans <- c(fake_project(name = "a"), fake_project(name = "b"))
  said <- capture_messages(run_plans(plans, mode = "estimate", workers = 0, budget = 1))
  expect_match(said, "  a: .* more expected", all = FALSE)
  expect_match(said, "  b: .* more expected", all = FALSE)
})

test_that("in an estimate, no method starts early", {
  plan <- compare(plan = sub("mcse,0.1", "mcse,0.01", compare_plan))
  progress <- quiet_run(plan, mode = "estimate")
  expect_identical(progress$status, c("needs more", "needs more"))
  expect_length(saved_files(plan), 4)
})
