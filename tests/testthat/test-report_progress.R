test_that("the longest batches come first, of tasks that need more and have run", {
  run <- part_of_a_run()
  run$tasks$a$batch <- 25
  one <- run$tasks$a
  run$tasks$short <- replace(one, c("same_datasets", "batch"), list("short", 2))
  run$tasks$complete <- replace(one, c("same_datasets", "wanted"), list("complete", 3))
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
  expect_identical(seconds_in_words(0.2), "less than a second")
  expect_identical(seconds_in_words(9000), "about 2.5 hours")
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
  expect_match(expected_in_words(run, 0.01), "^less than 0.1 more.*on 1 worker[)]")
})

test_that("an estimate says per study what is left", {
  plans <- c(fake_project(name = "a"), fake_project(name = "b"))
  said <- capture_messages(run_plans(plans, mode = "estimate", workers = 0, budget = 1))
  expect_match(said, "  a: .* more expected", all = FALSE)
  expect_match(said, "  b: .* more expected", all = FALSE)
  expect_match(said, "a/number_n1: .* per dataset, so a batch of 5 takes", all = FALSE)
})
