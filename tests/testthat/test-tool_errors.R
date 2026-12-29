test_that("an error names the function that the user called, however deep it is found", {
  called <- function(code) {
    rlang::call_name(conditionCall(rlang::catch_cnd(code, "error")))
  }
  plan <- local_study("arg_n,target_type,target,batch\n1,count,1.5,1")
  expect_identical(
    called(run_plans(plan, workers = 0, budget = 1)),
    "run_plans"
  )
  expect_identical(called(read_results(plan)), "read_results")
  expect_identical(called(read_study(plan)), "read_study")
  expect_identical(called(mcse_proportion(2)), "mcse_proportion")
  # an exported function that uses another one
  plan <- local_study("arg_n,target_type,target,batch\n1,count,1,1")
  quiet_run(plan)
  expect_identical(called(rerun_batch(plan, "number_n1", 9)), "rerun_batch")
  # an internal function on its own
  expect_identical(called(check_master_seed("a")), "check_master_seed")
})

test_that("text in the message itself is not run as code", {
  text <- "a {stop('run')} b"
  message <- rlang::catch_cnd(cli::cli_abort(as_plain_text(text)), "error")
  expect_identical(condition_text(message), text)
})
