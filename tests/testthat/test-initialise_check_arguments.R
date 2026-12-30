test_that("wrong settings and misspelled arguments are refused before anything runs", {
  study <- local_study()
  refused <- function(why, ..., workers = 0, budget = 1) {
    expect_error(
      run_simulations(study, ..., workers = workers, budget = budget),
      why
    )
  }
  for (wrong in list(-1, 1.5, "a", NA, 1:2, Inf, NULL)) {
    refused("`workers` must be a whole number", workers = wrong)
  }
  for (wrong in list(-1, "1", NA)) {
    refused("`budget` must be one number", budget = wrong)
  }
  refused("`cores_per_worker` must be", cores_per_worker = 0)
  refused("`cores_per_worker` must be", cores_per_worker = 1.5)
  refused("`max_failed` must be", max_failed = NA)
  refused("`max_lost` must be", max_lost = 0)
  refused("`max_minutes` must be", max_minutes = 0)
  refused("`retry_failed` must be TRUE or FALSE", retry_failed = NA)
  refused("`check_saved` must be TRUE or FALSE", check_saved = "no")
  refused("`mode` must be one of", mode = NULL)
  refused("`replace` is only for", replace = list(draw = function(n) 1))
  refused(
    "`replace` is only for",
    mode = "smoke",
    replace = list(draw = function(n) 1)
  )
  refused("`datasets` is only for", datasets = 4)
  refused("`datasets` is only for", mode = "estimate", datasets = 10)
  expect_error(
    run_simulations(study, worker = 1, budget = 1),
    "no argument `worker`"
  )
  expect_error(run_simulations(workers = 0, budget = 1), "at least one study")
  expect_length(saved_files(study), 0)
  progress <- quiet_run(study, budget = Inf, max_failed = Inf, max_lost = Inf)
  expect_identical(progress$status, c("done", "done"))
})

test_that("a dry run and a smoke test check what only they have", {
  study <- local_study()
  refused <- function(why, ..., mode = "dry") {
    expect_error(run_simulations(study, ..., mode = mode), why)
  }
  refused("2 or more", datasets = 1, mode = "smoke")
  refused("same name", study, mode = "smoke")
  refused("each with the name", replace = list(function(n) 1))
  refused("each with the name", replace = list(draw = 1))
  expect_message(
    run_simulations(
      study,
      mode = "dry",
      replace = list(no_such = function(n) 1)
    ),
    "Not used.*no_such"
  ) |>
    suppressMessages()
})

test_that("more cores than there are give a warning that says what would fit", {
  expect_warning(
    warn_about_cores(32, 4, cores = 32),
    "32 workers x 4 cores = 128 cores, but there are 32. Use at most 8 of these workers",
    fixed = TRUE
  )
  expect_warning(
    warn_about_cores(0, 4, cores = 2),
    "1 worker x 4 cores .* at most 2 cores per worker"
  )
  expect_no_warning(warn_about_cores(8, 4, cores = 32))
  expect_no_warning(warn_about_cores(0, 1, cores = 1))
  study <- local_study()
  expect_warning(quiet_run(study, cores_per_worker = 1e5), "Use at most")
})

test_that("the option mc.cores of a session is not the number of cores there are", {
  there_are <- cores_here()
  withr::local_options(mc.cores = 1)
  expect_identical(cores_here(), there_are)
})

test_that("an error about the arguments says what is wrong and what to do", {
  study <- local_study()
  expect_snapshot(error = TRUE, {
    run_simulations(study, workers = 1.5, budget = 1)
    run_simulations(study, mode = "quick")
    run_simulations(study, mode = "dry")
    run_simulations(study, max_minute = 1)
  })
})
