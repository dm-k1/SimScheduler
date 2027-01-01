test_that("core hours are the seconds times the cores of a batch", {
  expect_equal(hours_spent(part_of_a_run()), 120 * 4 / 3600)
})

test_that("what a task still costs is what it lacks, times its median dataset", {
  expect_equal(hours_expected(part_of_a_run()), c(a = 2 * 20 * 4 / 3600))
  expect_equal(
    hours_expected(part_of_a_run(seconds = numeric())),
    c(a = NA_real_)
  )
  expect_equal(hours_expected(part_of_a_run("set aside: why")), c(a = 0))
})

test_that("an estimate goes on when the whole run is over the budget, not when it is itself", {
  study <- local_study(
    "n = c(1, 2)",
    "precision_measure = measure_count(5000), batch = 2",
    with_number("Sys.sleep(0.02)")
  )
  expect_message(
    progress <- run_simulations(
      study,
      mode = "estimate",
      workers = 0,
      budget = 5 / 3600
    ),
    "This is an estimate"
  )
  expect_identical(progress$status, c("needs more", "needs more"))
  expect_gt(sum(progress$core_hours_left), 5 / 3600)
  study <- local_study(code = with_number("Sys.sleep(0.02)"))
  expect_identical(
    quiet_run(study, mode = "estimate", budget = 0)$status[2],
    "stopped"
  )
})
