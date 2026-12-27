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
