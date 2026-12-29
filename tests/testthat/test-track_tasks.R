test_that("a run checks the code once, and reading results never does", {
  plan <- local_study()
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

test_that("over the budget, only what was still running is stopped", {
  run <- new.env()
  run$settings <- list(budget = 1)
  run$groups <- list(a = "a", b = "b", c = "c")
  run$status <- lapply(
    c(a = "done", b = "running", c = "set aside: why"),
    function(state) list(state = state)
  )
  expect_message(track_stopped(run), "more than the budget of 1 core hours")
  expect_identical(
    vapply(run$status, `[[`, "", "state"),
    c(a = "done", b = "stopped", c = "set aside: why")
  )
})
