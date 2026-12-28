## Part of a run: a task that needs 5 datasets and has these
part_of_a_run <- function(state = "running", seconds = c(10, 20, 90), cores = 4) {
  datasets <- data.frame(dataset = seq_along(seconds), seconds, error = rep(NA, length(seconds)))
  task <- list(datasets = datasets, wanted = 5, same_datasets = "a", group = "g")
  list(tasks = list(a = task), status = list(g = list(state = state)), cores_per_worker = cores)
}

test_that("core hours are the seconds times the cores of a batch", {
  expect_equal(hours_spent(part_of_a_run()), 120 * 4 / 3600)
})

test_that("what a task still costs is what it lacks, times its median dataset", {
  expect_equal(hours_expected(part_of_a_run()), c(a = 2 * 20 * 4 / 3600))
  expect_equal(hours_expected(part_of_a_run(seconds = numeric())), c(a = NA_real_))
  expect_equal(hours_expected(part_of_a_run("set aside: why")), c(a = 0))
})

test_that("a batch takes its datasets times the median of its task, and is unknown before that", {
  run <- part_of_a_run()
  run$tasks$b <- part_of_a_run(seconds = numeric())$tasks$a
  batch <- function(task, datasets) list(task = task, work = list(datasets = datasets))
  batches <- list(batch("a", 1:3), batch("b", 1), batch("a", 4))
  expect_equal(expected_seconds(run, batches), c(3 * 20, Inf, 20))
})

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

test_that("an estimate goes on when the whole run is over the budget, not when it is itself", {
  plan <- fake_project(
    "arg_n,target_type,target,batch\n1,count,5000,2\n2,count,5000,2",
    with_number("Sys.sleep(0.02)")
  )
  expect_message(
    progress <- run_plans(plan, mode = "estimate", workers = 0, budget = 5 / 3600),
    "This is an estimate"
  )
  expect_identical(progress$status, c("needs more", "needs more"))
  expect_gt(sum(progress$core_hours_left), 5 / 3600)
  plan <- fake_project(code = with_number("Sys.sleep(0.02)"))
  expect_identical(quiet_run(plan, mode = "estimate", budget = 0)$status[2], "stopped")
})

test_that("an estimate says per study what is left", {
  plans <- c(fake_project(name = "a"), fake_project(name = "b"))
  said <- capture_messages(run_plans(plans, mode = "estimate", workers = 0, budget = 1))
  expect_match(said, "  a: .* more expected", all = FALSE)
  expect_match(said, "  b: .* more expected", all = FALSE)
  expect_match(said, "a/number_n1: .* per dataset, so a batch of 5 takes", all = FALSE)
})
