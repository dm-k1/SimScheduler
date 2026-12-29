test_that("the longest batches come first, of tasks that need more and have run", {
  run <- part_of_a_run()
  run$tasks$a$batch <- 25
  one <- run$tasks$a
  run$tasks$short <- replace(one, c("same_datasets", "batch"), list("short", 2))
  run$tasks$complete <- replace(
    one,
    c("same_datasets", "wanted"),
    list("complete", 3)
  )
  run$tasks$not_run <- replace(
    one,
    c("same_datasets", "datasets"),
    list("not_run", one$datasets[0, ])
  )
  lines <- c(
    "a: about 20 seconds per dataset, so a batch of 25 takes about 8 minutes",
    "short: about 20 seconds per dataset, so a batch of 2 takes about 40 seconds"
  )
  expect_identical(longest_batches(run), lines)
  expect_identical(longest_batches(run, most = 1), lines[1])
})

test_that("the slowest tasks come first, without those that are quick or have not run", {
  run <- part_of_a_run()
  one <- run$tasks$a
  takes <- function(seconds) {
    one$datasets$seconds <- rep(seconds, nrow(one$datasets))
    one
  }
  not_run <- replace(one, "datasets", list(one$datasets[0, ]))
  run$tasks <- list(
    quick = takes(0.5),
    slow = takes(30),
    not_run = not_run,
    slowest = takes(600)
  )
  lines <- c(
    "slowest: about 10 minutes per dataset",
    "slow: about 30 seconds per dataset"
  )
  expect_identical(slowest_tasks(run), lines)
  expect_identical(slowest_tasks(run, most = 1), lines[1])
  run$tasks <- run$tasks[c("quick", "not_run")]
  expect_length(slowest_tasks(run), 0)
})

test_that("the report gives the time on the workers, and says what is not known yet", {
  run <- part_of_a_run()
  run$settings <- list(workers = 5)
  expect_identical(
    expected_in_words(run, c(10, 30)),
    "about 40.0 more expected (2.0 hours on 5 workers)."
  )
  expect_match(expected_in_words(run, c(10, NA, NA)), "without 2 tasks")
  run$settings$workers <- 0
  expect_match(
    expected_in_words(run, 0.01),
    "^less than 0.1 more.*on 1 worker[)]"
  )
})

test_that("an estimate says per study what is left", {
  plans <- c(local_study(name = "a"), local_study(name = "b"))
  said <- capture_messages(run_plans(
    plans,
    mode = "estimate",
    workers = 0,
    budget = 1
  ))
  expect_match(said, "  a: .* more expected", all = FALSE)
  expect_match(said, "  b: .* more expected", all = FALSE)
  expect_match(
    said,
    "a/number_n1: .* per dataset, so a batch of 5 takes",
    all = FALSE
  )
})

test_that("a smoke test and a full run say which tasks are slowest, a dry run does not", {
  local_mocked_bindings(slowest_tasks = function(run) "fake: slow")
  plan <- local_study()
  said <- function(...) {
    paste(capture_messages(run_plans(plan, ...)), collapse = "")
  }
  slowest <- "The slowest tasks:\n  fake: slow"
  expect_match(said(mode = "smoke"), slowest)
  expect_match(said(workers = 0, budget = 1), slowest)
  stand_in <- list(draw = function(n) stats::rnorm(1))
  expect_no_match(said(mode = "dry", replace = stand_in), "slowest")
})

test_that("the progress table has the median time of a dataset", {
  plan <- local_study(
    "arg_n,target_type,target,batch\n1,count,3,3",
    with_number("Sys.sleep(if (dataset == 1) 0.3 else 0.03)")
  )
  progress <- quiet_run(plan)
  seconds <- saved_batches(plan)[[1]]$datasets$seconds
  expect_gt(seconds[1], 0.2)
  expect_equal(progress$seconds_per_dataset, median(seconds))
})

test_that("the report counts the groups that are done and those that are set aside", {
  run <- part_of_a_run()
  run$settings <- list(workers = 1)
  run$status <- lapply(
    c(g = "running", a = "done", b = "done", c = "set aside: why"),
    function(state) list(state = state)
  )
  expect_message(report(run), "^2 of 4 groups done, 1 set aside[.]")
})
