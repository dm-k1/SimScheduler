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

## Part of a run with a fixed number of datasets, or one that is measured
expected_of <- function(hours, measured = FALSE, state = "running") {
  run <- part_of_a_run(state)
  run$settings <- list(workers = 5)
  run$tasks <- lapply(hours, function(x) {
    c(run$tasks$a, target = list(list(measured = measured)))
  })
  expected_in_words(run, hours)
}

test_that("the report gives the time on the workers", {
  expect_identical(
    expected_of(c(a = 10, b = 30)),
    "about 40.0 more expected (2.0 hours on 5 workers)."
  )
  expect_match(expected_of(c(a = 0.01)), "^less than 0.1 more")
  expect_match(expected_of(c(a = 0)), "^about 0.0 more")
})

test_that("the report does not promise less than it can take", {
  # it can need more after it is measured
  expect_identical(
    expected_of(c(a = 10, b = 30), measured = TRUE),
    "at least 40.0 more expected (at least 2.0 hours on 5 workers)."
  )
  expect_match(expected_of(c(a = 0), measured = TRUE, "done"), "^about 0.0")
  expect_match(expected_of(c(a = 0.01), measured = TRUE), "expected so far")
  # the time on the clock can be too short to say more
  expect_match(
    expected_of(c(a = 0.2), measured = TRUE),
    "at least 0.2 more expected (less than 0.1 hours",
    fixed = TRUE
  )
  aside <- expected_of(c(a = 0), measured = TRUE, "set aside: why")
  expect_match(aside, "^about 0.0 more expected [(]")
  # nothing is known of a task of which no dataset is back
  expect_identical(
    expected_of(c(a = 40, b = NA, c = NA)),
    "at least 40.0 more expected (at least 2.0 hours on 5 workers), and 2 tasks not known yet."
  )
  expect_identical(
    expected_of(c(a = 0.01, b = NA)),
    "it is not known yet how many more, and 1 task has nothing back."
  )
})

test_that("an estimate says per study what is left", {
  plans <- c(local_study(name = "a"), local_study(name = "b"))
  said <- capture_messages(run_simulations(
    plans,
    mode = "estimate",
    workers = 0,
    budget = 1
  ))
  expect_match(said, "^  a: .* more expected so far", all = FALSE)
  expect_match(said, "^  b: .* more expected so far", all = FALSE)
  expect_match(
    said,
    "a/number_n1: .* per dataset, so a batch of 5 takes",
    all = FALSE
  )
})

test_that("a smoke test and a full run say which tasks are slowest, a dry run does not", {
  local_mocked_bindings(slowest_tasks = function(run) "fake: slow")
  study <- local_study()
  said <- function(...) {
    paste(capture_messages(run_simulations(study, ...)), collapse = "")
  }
  slowest <- "The slowest tasks:\n  fake: slow"
  expect_match(said(mode = "smoke"), slowest)
  expect_match(said(workers = 0, budget = 1), slowest)
  stand_in <- list(draw = function(n) stats::rnorm(1))
  expect_no_match(said(mode = "dry", replace = stand_in), "slowest")
})

test_that("the progress table has the median time of a dataset", {
  study <- local_study(
    "n = 1",
    "datasets_needed = 3, batch = 3",
    with_number("Sys.sleep(if (dataset == 1) 0.3 else 0.03)")
  )
  progress <- quiet_run(study)
  seconds <- saved_batches(study)[[1]]$datasets$seconds
  expect_gt(seconds[1], 0.2)
  expect_equal(progress$seconds_per_dataset, median(seconds))
})

test_that("the report counts groups and datasets, so it moves while a group is busy", {
  run <- part_of_a_run()
  run$settings <- list(workers = 1)
  one <- c(run$tasks$a, target = list(list(measured = FALSE)))
  other <- function(id, wanted) {
    replace(one, c("same_datasets", "wanted", "group"), list(id, wanted, id))
  }
  run$tasks <- list(a = one, done = other("done", 3), aside = other("aside", 9))
  run$status <- lapply(
    c(g = "running", done = "done", aside = "set aside: why"),
    function(state) list(state = state)
  )
  run$running <- list(
    list(work = list(datasets = 4)),
    list(work = list(datasets = 5:6))
  )
  # 3 of 5, and 3 of 3; those of a task that is set aside are not needed
  expect_message(
    report(run),
    "^1 of 3 groups done, 1 set aside. Datasets: 6 of 8 back, 3 running.\n.*Core hours: "
  )
  run$tasks$a$target$measured <- TRUE
  expect_message(report(run), "Datasets: 6 of at least 8 back")
})

test_that("messages and warnings show names as they are, also with braces", {
  code <- paste(fake_code, "\nsummarise_study <- function(results) stop('{n}')")
  study <- local_study(code = code, name = "fake {n}")
  expect_warning(
    said <- capture_messages(run_simulations(study, workers = 0, budget = 1)),
    "fake \\{n\\}: all results are saved.*\\{n\\}"
  )
  expect_match(said, "fake \\{n\\}/number_n1: done, ", all = FALSE)
})

test_that("the study of a smoke test can be copied from the message, however long", {
  withr::local_options(cli.condition_width = 30)
  study <- local_study()
  folder <- withr::local_tempdir("a folder with spaces ")
  settings <- list(mode = "smoke", workers = 0, folder = folder)
  local_mocked_bindings(run_managers = function(study_file, settings) {
    run <- list(
      studies = list(list(study_file = file.path(folder, "a b c d.R")))
    )
    list(fine = checks_in_words(run, list()))
  })
  said <- paste(capture_messages(try_managers(study, settings)), collapse = "")
  # Windows gives the folder with \\, and the message has it with /
  path <- gsub("\\", "/", file.path(folder, "a b c d.R"), fixed = TRUE)
  expect_match(said, path, fixed = TRUE)
})
