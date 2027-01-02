now <- as.POSIXct("2026-01-01 12:00:00", tz = "UTC")

## What read_run() gives, made up. `tasks`: changes in the columns of the table
made_up_run <- function(tasks = list(), about = list(), events = NULL) {
  table <- data.frame(
    study = "a_study",
    setting = c("mean_n10", "mean_n20", "mean_n30"),
    method = NA_character_,
    group = c("mean_n10", "mean_n20", "mean_n30"),
    precision_measure = "measure_own",
    status = "running",
    asked_for = 50,
    still_needed = 20,
    failed = 0,
    seconds_per_dataset = 10,
    to_run = 20,
    batch = 10,
    batches_back = 3,
    last_back = now - c(30, 10, 20),
    batches_running = 1,
    running_since = now - 5
  )
  table[names(tasks)] <- tasks
  about_run <- list(
    mode = "full",
    state = "running",
    started = now - 3723,
    updated = now - 3,
    workers = 4,
    busy = 3,
    core_hours = 1.25,
    budget = 10,
    not_timed = 0,
    seconds_left = 100,
    at_least = TRUE
  )
  about_run[names(about)] <- about
  list(about = about_run, tasks = table, events = events)
}
shown <- function(run, high = 40, wide = 120) {
  dashboard(run, high, wide, now, colours = FALSE)
}

test_that("the top says how far the whole run is", {
  lines <- shown(made_up_run())
  # the time goes on after the run wrote it
  expect_identical(
    lines[1],
    "Run: running 1:02:03. Time left: at least 0:01:37."
  )
  expect_match(
    lines[2],
    "No failed datasets. +3 of 4 workers busy. +Core hours: 1.2 of 10"
  )
  expect_match(
    lines[3],
    "a  .* 0 of 3 tasks done   90 of at least 150 datasets"
  )
  not_yet <- made_up_run(about = list(seconds_left = NA_real_, not_timed = 2))
  expect_match(
    shown(not_yet)[1],
    "Time left: not known yet (2 tasks not timed).",
    fixed = TRUE
  )
})

test_that("an estimate has a line for itself and one for the full run", {
  about <- list(
    mode = "estimate",
    at_least = FALSE,
    not_measured = 0,
    seconds_after = 7200,
    after_at_least = TRUE
  )
  lines <- shown(made_up_run(about = about))
  expect_identical(
    lines[1],
    "Estimate: running 1:02:03. Time left: about 0:01:37."
  )
  expect_identical(lines[2], "The full run after this: at least 2:00:00.")
  expect_match(lines[4], "tasks ready   90 of 150 datasets")
})

test_that("a late task is on top, and then comes the newest batch", {
  order_of <- function(run) {
    lines <- grep("^a +mean", shown(run), value = TRUE)
    sub("^a +(mean_n[0-9]+) .*", "\\1", lines)
  }
  expect_identical(
    order_of(made_up_run()),
    c("mean_n20", "mean_n30", "mean_n10")
  )
  # a batch takes 100 seconds: 300 is not late yet, and 301 is
  since <- now - c(301, 5, 300)
  late <- made_up_run(list(running_since = since))
  expect_identical(order_of(late), c("mean_n10", "mean_n20", "mean_n30"))
  expect_match(shown(late), "mean_n10 .* runs +5 min now", all = FALSE)
  # what waits for a worker comes after what runs
  idle <- made_up_run(list(batches_running = c(1, 0, 1)))
  expect_identical(order_of(idle), c("mean_n30", "mean_n10", "mean_n20"))
  # a batch of a second that takes ten is nothing special
  quick <- made_up_run(list(
    running_since = now - 10,
    seconds_per_dataset = 0.1
  ))
  expect_false(any(is_late(quick$tasks, now)))
})

test_that("a task that is done leaves the list, and one that waits is counted", {
  tasks <- list(
    status = c("done", "running", "running"),
    still_needed = c(0, 20, 50),
    to_run = c(0, 20, 50),
    last_back = c(now, now, NA),
    batches_running = c(0, 1, 0)
  )
  lines <- shown(made_up_run(tasks))
  expect_no_match(lines, "mean_n10")
  expect_match(lines, "mean_n20 +30 of 50 ", all = FALSE)
  expect_match(lines, "... and 1 not started yet", fixed = TRUE, all = FALSE)
})

test_that("it never is larger than the window, and shows both lists", {
  many <- made_up_run()
  many$tasks <- many$tasks[rep(1:3, 30), ]
  many$tasks$setting <- many$tasks$group <- paste0(
    "a_very_long_name_of_a_task_n",
    1:90
  )
  many$events <- data.frame(
    at = now - 1:50,
    study = "a_study",
    kind = "done",
    setting = paste0("a_very_long_name_of_a_task_n", 1:50),
    count = "100",
    note = "datasets"
  )
  for (high in c(15, 24, 50)) {
    lines <- shown(many, high, 80)
    expect_length(lines, high)
    expect_lte(max(nchar(lines)), 80)
    expect_match(lines, "[.]{3} and [0-9]+ more", all = FALSE)
    expect_match(lines, "done 100 datasets", all = FALSE)
  }
  # the newest is first
  expect_match(
    grep("done 100 datasets", lines, value = TRUE)[1],
    "_n1 |a_n1 "
  )
  coloured <- dashboard(many, 24, 60, now)
  expect_lte(max(nchar(cli::ansi_strip(coloured))), 60)
})

test_that("it says when the run gives no news, is over or begins", {
  quiet <- made_up_run(about = list(updated = now - 200))
  expect_match(
    shown(quiet),
    "No news from the run for 0:03:20. Has it",
    all = FALSE
  )
  over <- made_up_run(about = list(state = "finished", updated = now - 200))
  expect_match(shown(over)[1], "^Run: finished at .*, after 0:58:43[.]$")
  stopped <- made_up_run(
    list(running_since = now - 5000),
    list(state = "stopped")
  )
  expect_match(shown(stopped), "^NOT DONE", all = FALSE)
  expect_no_match(shown(stopped), "RUNNING|runs ")
  begins <- made_up_run(about = list(state = "starting"))
  begins["tasks"] <- list(NULL)
  expect_match(shown(begins)[1], "reads what is saved")
})

test_that("a name that is too long keeps what tells tasks apart", {
  tasks <- data.frame(
    study = c("a", "a", "a", "b"),
    setting = c(
      "known_k3_n50_far",
      "known_k3_n60_far",
      "other_k3_n50",
      "known_x"
    )
  )
  short <- function(wide) {
    short_names(tasks$setting[1:3], wide, tasks$study[1:3], tasks)
  }
  expect_identical(short(16), tasks$setting[1:3])
  expect_identical(short(12), c("known_n50", "known_n60", "other_k3_n50"))
  expect_identical(cut_middle("abcdefghij", 6), "ab..ij")
})

test_that("a study is called by the first part of its name that no other has", {
  expect_identical(
    unname(short_studies(c("2a_one", "3b_fixed_r", "3b_prior_n", "3b_fixed"))),
    c("2a", "3b_fixed_r", "3b_prior", "3b_fixed")
  )
})

test_that("the numbers of all lines are right under each other", {
  tasks <- list(
    asked_for = c(25, 165, 1251),
    still_needed = c(20, 20, 20),
    last_back = now - c(5, 10, 6000)
  )
  lines <- grep("mean_n|RUNNING", shown(made_up_run(tasks)), value = TRUE)
  expect_length(unique(nchar(lines)), 1)
  # also when the numbers are wider than the heading
  expect_identical(
    regexpr("datasets", lines[1])[1] + 8,
    regexpr("5 of   25", lines[2])[1] + 9
  )
  expect_match(lines[2], "   5 of   25 .*   5 s ago$")
  expect_match(lines[3], " 145 of  165 .*  10 s ago$")
  expect_match(lines[4], "1231 of 1251 .* 1[.]7 h ago$")

  # units of another length, and a task that is late or has nothing back
  tasks <- list(
    last_back = c(now - 7, now - 130, NA),
    running_since = now - c(5, 5, 7200)
  )
  lines <- grep("mean_n", shown(made_up_run(tasks)), value = TRUE)
  expect_match(lines[1], " runs 2[.]0 h   now$")
  expect_match(lines[2], "        7 s   ago$")
  expect_match(lines[3], "        2 min ago$")
})

test_that("each column says what it is, and method only when there are methods", {
  heading <- function(run) grep("^RUNNING", shown(run), value = TRUE)
  expect_match(heading(made_up_run()), "^RUNNING  setting +datasets")
  methods <- made_up_run(list(method = c("mean", NA, "trimmed_mean")))
  expect_match(heading(methods), "^RUNNING  setting +method +datasets")
  # names begin below their heading, and numbers end below it
  start <- function(name) regexpr(name, heading(methods))[1]
  lines <- grep("mean_n", shown(methods), value = TRUE)
  first <- start("method")
  expect_setequal(substr(lines, first, first), c("m", " ", "t"))
  last <- start("datasets") + 7
  expect_identical(unique(substr(lines, last - 7, last)), "30 of 50")
  last <- start("batches") + 6
  expect_identical(unique(substr(lines, last - 1, last)), " 3")
})

test_that("what happened has its numbers under each other, and fits", {
  happened <- data.frame(
    at = now - 1:4,
    study = "a_study",
    kind = c("needs", "done", "failed", "set aside"),
    setting = c("mean_n10", "mean_n20", "mean_n30", "mean_n30"),
    count = c("5", "1200", "1", ""),
    note = c(
      "datasets more",
      "datasets",
      "dataset: no fit",
      "why"
    )
  )
  lines <- utils::tail(shown(made_up_run(events = happened), wide = 80), 4)
  expect_match(lines[1], "mean_n10      needs    5 datasets more$")
  expect_match(lines[2], "mean_n20       done 1200 datasets$")
  expect_match(lines[3], "mean_n30     failed    1 dataset: no fit$")
  expect_match(lines[4], "mean_n30  set aside      why$")
})

test_that("methods with settings can be told apart, also when they are long", {
  settings <- expand.grid(
    c("scale0.5", "scale1"),
    c("informed_normal", "informed_cauchy")
  )
  method <- c(
    paste("bayes", settings[[2]], settings[[1]], "draws4000", sep = "_"),
    "the t-test"
  )
  run <- made_up_run()
  run$tasks <- run$tasks[rep(1, 10), ]
  run$tasks$setting <- rep(c("make_n50_beta0", "make_n50_beta0.5"), each = 5)
  run$tasks$group <- run$tasks$setting
  run$tasks$method <- rep(method, 2)
  run$events <- data.frame(
    at = now - 1:3,
    study = "a_study",
    kind = c("set aside", "failed", "done"),
    setting = c(
      paste0("make_n50_beta0/", method[3]),
      "make_n50_beta0/the-t-test",
      "make_n50_beta0.5"
    ),
    count = c("", "2", "50"),
    note = c("whole task: no fit", "datasets: no fit", "datasets")
  )

  # with room for all of it, nothing is left out
  wide <- shown(run, wide = 200)
  for (name in method) {
    expect_length(grep(paste0(" ", name, " "), wide, fixed = TRUE), 2)
  }
  # what they share goes first
  for (size in c(90, 100)) {
    lines <- shown(run, wide = size)
    expect_true(all(nchar(lines) <= size))
    for (name in c(
      "normal_scale0.5",
      "normal_scale1",
      "cauchy_scale0.5",
      "cauchy_scale1"
    )) {
      expect_length(grep(paste0(" bayes_", name, " "), lines, fixed = TRUE), 2)
    }
    expect_length(grep("the t-test", lines, fixed = TRUE), 2)
    aside <- grep("set aside", lines, value = TRUE)
    expect_match(aside, "make_beta0/bayes_cauchy_scale0.5 .*whole task")
  }
})
