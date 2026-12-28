test_that("core hours are the seconds times the cores of a batch", {
  expect_equal(hours_spent(part_of_a_run()), 120 * 4 / 3600)
})

test_that("what a task still costs is what it lacks, times its median dataset", {
  expect_equal(hours_expected(part_of_a_run()), c(a = 2 * 20 * 4 / 3600))
  expect_equal(hours_expected(part_of_a_run(seconds = numeric())), c(a = NA_real_))
  expect_equal(hours_expected(part_of_a_run("set aside: why")), c(a = 0))
})

test_that("a batch takes its datasets times the median of its task, and is unknown before that", {
  run <- part_of_a_run()
  run$tasks$b <- part_of_a_run(seconds = numeric())$tasks$a
  batch <- function(task, datasets) list(task = task, work = list(datasets = datasets))
  batches <- list(batch("a", 1:3), batch("b", 1), batch("a", 4))
  expect_equal(expected_seconds(run, batches), c(3 * 20, Inf, 20))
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
