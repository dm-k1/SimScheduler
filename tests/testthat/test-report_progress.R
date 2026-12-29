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

test_that("a smoke test and a full run say which tasks are slowest, a dry run does not", {
  code <- "
    number <- function(n) { Sys.sleep(n); rnorm(1) }
    as_it_is <- function(data) list(measured = data.frame(value = data))
    summarise_study <- function(results) aggregate(value ~ n, results, mean)
  "
  plan <- fake_project("arg_n,target_type,target,batch\n1.1,count,1,1", code)
  said <- function(...) {
    capture_messages(
      progress <<- run_plans(plan, ..., workers = 0, budget = 1)
    )
  }
  progress <- NULL
  slowest <- "The slowest tasks:\n  fake/number_n1.1: about 1 seconds per dataset"

  smoke <- said(mode = "smoke", datasets = 2)
  expect_match(smoke, slowest, fixed = TRUE, all = FALSE)
  expect_gt(progress$seconds_per_dataset, 1)

  full <- said(mode = "full")
  expect_match(full, slowest, fixed = TRUE, all = FALSE)
  expect_gt(progress$seconds_per_dataset, 1)

  slow_too <- list(number = function(n) {
    Sys.sleep(n)
    rnorm(1)
  })
  dry <- said(mode = "dry", datasets = 2, replace = slow_too)
  expect_no_match(dry, "slowest")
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
  plans <- c(fake_project(name = "a"), fake_project(name = "b"))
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
