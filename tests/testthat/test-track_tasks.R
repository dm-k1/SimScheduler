test_that("a run checks the code once, and reading results never does", {
  plan <- fake_project()
  checked <- 0
  original <- check_code
  local_mocked_bindings(check_code = function(run, extra) {
    checked <<- checked + 1
    original(run, extra)
  })
  quiet_run(plan)
  expect_identical(checked, 1)
  read_results(plan)
  summarise_plan(plan)
  run_one(plan, "number_n1", 1)
  expect_identical(checked, 1)
})
