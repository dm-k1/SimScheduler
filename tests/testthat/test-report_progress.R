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
  # each is a row of its own, in the same state
  run$tasks <- lapply(stats::setNames(nm = names(hours)), function(name) {
    task <- c(run$tasks$a, target = list(list(measured = measured)))
    task$group <- name
    task
  })
  run$status <- lapply(run$tasks, function(task) list(state = state))
  expected_in_words(run, hours)
}

test_that("the report gives the time on the workers", {
  expect_identical(
    expected_of(c(a = 10, b = 30)),
    "about 2.0 hours on 5 workers (40.0 core hours)."
  )
  expect_match(
    expected_of(c(a = 0.01)),
    "^less than 0.1 hours .*less than 0.1 core hours"
  )
  expect_match(expected_of(c(a = 0)), "(0.0 core hours)", fixed = TRUE)
})

test_that("the report does not promise less than it can take", {
  # it can need more after it is measured
  expect_identical(
    expected_of(c(a = 10, b = 30), measured = TRUE),
    "at least 2.0 hours on 5 workers (at least 40.0 core hours)."
  )
  expect_match(expected_of(c(a = 0), measured = TRUE, "done"), "^0.0 hours")
  expect_match(expected_of(c(a = 0.01), measured = TRUE), "workers so far")
  # the time on the clock can be too short to say more
  expect_match(
    expected_of(c(a = 0.2), measured = TRUE),
    "less than 0.1 hours on 5 workers so far (at least 0.2 core hours)",
    fixed = TRUE
  )
  aside <- expected_of(c(a = 0), measured = TRUE, "set aside: why")
  expect_match(aside, "^0.0 hours")
  # nothing is known of a task of which no dataset is back
  expect_identical(
    expected_of(c(a = 40, b = NA, c = NA)),
    "at least 2.0 hours on 5 workers (at least 40.0 core hours), and 2 tasks not known yet."
  )
  expect_identical(
    expected_of(c(a = 0.01, b = NA)),
    "it is not known yet how many more, and 1 task has nothing back."
  )
})

test_that("an estimate also tells of a fixed number of datasets what it still needs", {
  study <- local_study(
    "n = 1",
    "precision_measure = measure_count(9), batch = 4"
  )
  said <- capture_messages(run_simulations(
    study,
    mode = "estimate",
    workers = 0,
    budget = 1
  ))
  expect_match(said, "first batch is back, 5 more datasets", all = FALSE)
})

test_that("an estimate says per study what is left", {
  plans <- c(local_study(name = "a"), local_study(name = "b"))
  said <- capture_messages(run_simulations(
    plans,
    mode = "estimate",
    workers = 0,
    budget = 1
  ))
  expect_match(said, "^  a: .* so far", all = FALSE)
  expect_match(said, "^  b: .* so far", all = FALSE)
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
  expect_no_match(said(mode = "dry", dry_replacements = stand_in), "slowest")
})

test_that("the progress table has the median time of a dataset", {
  study <- local_study(
    "n = 1",
    "precision_measure = measure_count(3), batch = 3",
    with_number("Sys.sleep(if (dataset == 1) 0.3 else 0.03)")
  )
  progress <- quiet_run(study)
  seconds <- saved_batches(study)[[1]]$datasets$seconds
  expect_gt(seconds[1], 0.2)
  expect_equal(progress$seconds_per_dataset, median(seconds))
})

## A run with these tasks, each a group of its own: a list of changes per task.
## Datasets take 20 seconds, and 3 of 5 are back
busy_run <- function(tasks, states, only_first_round = FALSE, workers = 2) {
  part <- part_of_a_run(seconds = c(20, 20, 20))
  run <- list2env(part)
  run$settings <- list(
    mode = if (only_first_round) "estimate" else "full",
    workers = workers,
    budget = 10,
    progress = "messages",
    only_first_round = only_first_round
  )
  run$tasks <- Map(
    function(change, id) {
      task <- part$tasks$a
      task$target <- list(measured = FALSE, first_round = function(row) 5)
      task$same_datasets <- id
      task$group <- id
      task$batch <- 2
      utils::modifyList(task, change)
    },
    tasks,
    names(tasks)
  )
  run$groups <- as.list(stats::setNames(nm = names(tasks)))
  run$status <- lapply(states, function(state) list(state = state))
  names(run$status) <- names(tasks)
  run$running <- list()
  run$busy <- 2
  run$over_budget <- FALSE
  run$started <- Sys.time() - 60
  run
}
measured <- list(target = list(measured = TRUE))
test_that("the last message counts groups and datasets", {
  tasks <- list(a = list(), done = list(wanted = 3), aside = list(wanted = 9))
  states <- c("running", "done", "set aside: why")
  # 3 of 5, and 3 of 3; those of a task that is set aside are not needed
  expect_message(
    report_last(busy_run(tasks, states)),
    "Finished after 0:01:0.*1 of 3 tasks done, 1 set aside. Datasets: 6 of 8[.].*Core hours: 0.2 of 10 spent"
  )
  tasks$a <- measured
  expect_message(
    report_last(busy_run(tasks, states)),
    "Datasets: 6 of at least 8"
  )
})

test_that("the time left is not known until every task is timed", {
  run <- busy_run(list(a = list(), b = list()), c("running", "running"))
  run$tasks$b$datasets <- run$tasks$b$datasets[0, ]
  expect_identical(
    left_in_words(time_left(run)),
    "Time left: not known yet (1 task not timed)."
  )
  # a task that is over needs no time
  run$status$b$state <- "set aside: why"
  expect_identical(left_in_words(time_left(run)), "Time left: about 0:00:40.")
})

test_that("the time left counts what runs already, and is as long as the longest batch", {
  run <- busy_run(list(a = list(wanted = 9)), "running", workers = 3)
  # 6 datasets of 20 seconds on 3 workers
  expect_equal(time_left(run)$seconds, 40)
  batch <- function(ago) {
    list(task = "a", started = Sys.time() - ago, work = list(datasets = 1:2))
  }
  run$running <- list(batch(30), batch(100))
  # 10 seconds left of one, nothing of the other, and one batch more
  expect_equal(time_left(run)$seconds, 40, tolerance = 0.01)
  run$settings$workers <- 1
  expect_equal(time_left(run)$seconds, 50, tolerance = 0.01)
  # over the budget nothing new starts
  run$over_budget <- TRUE
  expect_equal(time_left(run)$seconds, 10, tolerance = 0.05)
})

test_that("an estimate gives its own time and that of the full run apart", {
  # `a` still runs its first round, and `b` knows that it needs 13 more
  tasks <- list(
    a = measured,
    b = utils::modifyList(measured, list(wanted = 16))
  )
  run <- busy_run(tasks, c("running", "needs more"), only_first_round = TRUE)
  left <- time_left(run)
  expect_identical(left_in_words(left), "Time left: about 0:00:40.")
  expect_identical(
    after_in_words(left),
    "The full run after this: not known yet (1 task not measured)."
  )
  run$status$a$state <- "done"
  run$tasks$a$wanted <- 3
  left <- time_left(run)
  expect_equal(left$seconds, 0)
  expect_identical(
    after_in_words(left),
    "The full run after this: at least 0:02:10."
  )
})

test_that("a run says what it does, in a line for each step, and no more in between", {
  study <- local_study(
    "n = 1",
    "precision_measure = measure_count(4), batch = 1"
  )
  said <- capture_messages(run_simulations(study, workers = 0))
  steps <- c(
    "^Initialising SimScheduler",
    "^Loading study fake",
    "^Running 1 task in this session",
    "fake/number_n1: done",
    "^fake: all results in",
    "^fake: results tables in",
    "Finished after 0:00:"
  )
  expect_length(said, length(steps))
  for (i in seq_along(steps)) {
    expect_match(said[i], steps[i])
  }
  # with everything saved nothing runs
  said <- capture_messages(run_simulations(study, workers = 0))
  expect_match(said, "^Checking what is saved", all = FALSE)
  expect_no_match(said, "^Running")
})

test_that("it says how many tasks run, and how to look at them", {
  study <- local_study()
  said <- capture_messages(run_simulations(study, workers = 2))
  expect_match(
    said,
    "^Running 2 tasks on 2 workers.*watch_progress",
    all = FALSE
  )
})

test_that("a run tells when a task needs more, is done or has a failed dataset", {
  study <- local_study(
    "n = 1",
    "precision_measure = measure_own(0.2), first_datasets = 5, batch = 5",
    failing("dataset == 2")
  )
  said <- capture_messages(run_simulations(study, workers = 0, budget = 1))
  time <- "^[0-9]{2}:[0-9]{2}:[0-9]{2} fake/number_n1: "
  expect_match(said, paste0(time, "1 dataset failed: .*no fit"), all = FALSE)
  expect_match(
    said,
    paste0(time, "not precise enough yet, [0-9]+ more datasets?"),
    all = FALSE
  )
  expect_match(said, paste0(time, "done, .*, precise enough"), all = FALSE)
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
