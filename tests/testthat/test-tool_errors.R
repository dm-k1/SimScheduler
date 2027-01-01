test_that("an error names the function that the user called, however deep it is found", {
  called <- function(code) {
    rlang::call_name(conditionCall(rlang::catch_cnd(code, "error")))
  }
  study <- local_study("n = 1", "1.5")
  expect_identical(
    called(run_simulations(study, workers = 0, budget = 1)),
    "run_simulations"
  )
  expect_identical(called(read_results(study)), "read_results")
  expect_identical(called(read_study(study)), "read_study")
  expect_identical(called(mcse_proportion(2)), "mcse_proportion")
  # an exported function that uses another one
  study <- local_study(
    "n = 1",
    "precision_measure = measure_count(1), batch = 1"
  )
  quiet_run(study)
  expect_identical(called(read_batch(study, "number_n1", 9)), "read_batch")
  expect_identical(
    called(rerun_datasets(study, "no such", 1)),
    "rerun_datasets"
  )
  # an internal function on its own
  expect_identical(called(check_master_seed("a")), "check_master_seed")
})

test_that("text in the message itself is not run as code", {
  text <- "a {stop('run')} b"
  message <- rlang::catch_cnd(cli::cli_abort(as_plain_text(text)), "error")
  expect_identical(condition_text(message), text)
})
