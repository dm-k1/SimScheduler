## A study with `methods`, from start to finish

change <- function(from, to) sub(from, to, compare_code, fixed = TRUE)

test_that("every method runs on its own, on the same data, and they are measured together", {
  study <- local_compare()
  progress <- quiet_run(study)
  expect_identical(progress$method, c("mean", "the median"))
  expect_identical(progress$status, c("done", "done"))
  expect_equal(progress$asked_for[1], progress$asked_for[2])
  expect_true(all(startsWith(saved_files(study), "fake/sample_of_n5/")))
  expect_setequal(
    dirname(saved_files(study)),
    c("fake/sample_of_n5/mean", "fake/sample_of_n5/the-median")
  )

  results <- read_results(study)
  by_method <- split(results, results$method)
  expect_identical(by_method[[1]]$first, by_method[[2]]$first)
  expect_identical(by_method[[1]]$dataset, by_method[[2]]$dataset)
  # the precision of the one that is least precise
  mcse <- vapply(by_method, function(one) sd(one$value) / sqrt(nrow(one)), 1)
  expect_equal(progress$precision, rep(max(mcse), 2))
  expect_equal(nrow(summarise_results(study)), 2)
  file <- file.path(project_of(study), "results", "per_dataset", "fake.csv")
  expect_true("method" %in% names(read.csv(file)))
})

test_that("generate does not get the method, also with `...`", {
  study <- local_compare(
    change(
      "function(n)",
      "function(n, ...) if (...length() > 0) stop('sees it') else"
    )
  )
  expect_equal(quiet_run(study)$failed, c(0, 0))
})

test_that("a dataset that fails with one method counts for none", {
  study <- local_compare(
    change("mean(x),", "if (x[1] > 0.5) stop('no fit') else mean(x),"),
    stopping = "precision_measure = measure_count(12), batch = 4"
  )
  expect_message(
    progress <- run_simulations(
      study,
      max_failed_datasets = 50,
      workers = 0,
      budget = 1
    ),
    "done, 12 datasets$" # and not 12 for each method
  ) |>
    suppressMessages()
  expect_gt(progress$failed[1], 0)
  expect_equal(progress$failed[2], 0)
  good <- read_results(study, drop_failed = TRUE)
  by_method <- split(good$dataset, good$method)
  expect_identical(by_method[[1]], by_method[[2]])
  expect_length(by_method[[1]], 12)
  expect_true(all(good$first <= 0.5))

  # but it ran with every method, so you see how the others did
  results <- read_results(study)
  other <- split(results, results$method)
  expect_identical(other[[1]]$dataset, as.numeric(1:max(good$dataset)))
  expect_identical(other[[2]]$dataset, other[[1]]$dataset)
  failed <- other[[1]]$dataset[!is.na(other[[1]]$error)]
  expect_length(failed, progress$failed[1])
  expect_true(all(is.na(other[[1]]$value[failed])))
  expect_true(all(other[[2]]$first[failed] > 0.5))
})

test_that("the message and the table say which method sets the whole task aside", {
  fails <- change("mean(x),", "stop('no fit'),")
  study <- local_compare(fails)
  said <- capture_messages(
    progress <- run_simulations(study, workers = 0, max_failed_datasets = 3)
  )
  reason <- "too many datasets failed, 5 with max_failed_datasets = 3: no fit"
  expect_match(
    gsub("\\s+", " ", paste(said, collapse = " ")),
    paste("whole task set aside, because of mean:", reason),
    fixed = TRUE
  )
  expect_identical(
    progress$status,
    c(paste("set aside:", reason), "set aside with mean")
  )
  log <- readLines(file.path(project_of(study), "progress", "fake.log"))
  expect_match(
    grep("set aside", log, value = TRUE),
    paste0("sample_of_n5/mean\t\twhole task: ", reason),
    fixed = TRUE
  )

  one <- function(name) list(arguments = list(method = name))
  tasks <- lapply(c("a", "b", "c"), one)
  expect_identical(methods_in_words(tasks[1], 4), "a")
  expect_identical(methods_in_words(tasks[1:2], 4), "a and b")
  expect_identical(methods_in_words(tasks, 4), "a and 2 others")
  # then none of them is the cause, such as when generate fails
  expect_identical(methods_in_words(tasks, 3), "every method")
})

test_that("a new or changed method says nothing about the others; other changes do", {
  study <- local_compare()
  asked <- quiet_run(study)$asked_for[1]
  before <- snapshot(study)
  change_study(study, "mean(x),", "mean(x), half = function(x) mean(x) / 2,")
  progress <- quiet_run(study)
  expect_identical(progress$method, c("mean", "half", "the median"))
  expect_equal(progress$asked_for, rep(asked, 3))
  expect_identical(snapshot(study)[names(before)], before)
  results <- read_results(study)
  first <- split(results$first, results$method)
  expect_identical(first$half, first$mean)

  changed <- function(from, to) {
    change_study(study, from, to)
    error <- conditionMessage(tryCatch(quiet_run(study), error = identity))
    change_study(study, to, from)
    sum(grepl("^[*] fake/", strsplit(error, "\n")[[1]]))
  }
  expect_equal(changed("sd = 0.01", "sd = 0.02"), 1) # only that method
  expect_equal(changed("<- method(data)", "<- 2 * method(data)"), 3)
  expect_equal(changed("rnorm(n)", "rexp(n)"), 3)
})

test_that("a change in code that methods share counts for all that use it", {
  shared <- "
shared <- function(x) mean(x)
compared <- list(
  a = function(x) shared(x),
  b = function(x) shared(x) / 2,
  alone = function(x) median(x)
)
"
  own <- "compared <- list\\(.*?\n\\)\n"
  study <- local_compare(sub(
    paste0("(?s)", own),
    shared,
    compare_code,
    perl = TRUE
  ))
  quiet_run(study)
  change_study(
    study,
    "shared <- function(x) mean(x)",
    "shared <- function(x) sum(x)"
  )
  error <- conditionMessage(tryCatch(quiet_run(study), error = identity))
  expect_match(error, "sample_of_n5/a: ", fixed = TRUE)
  expect_match(error, "sample_of_n5/b: ", fixed = TRUE)
  expect_no_match(error, "sample_of_n5/alone", fixed = TRUE)
})

test_that("datasets can be run again with all methods or one", {
  study <- local_compare()
  quiet_run(study)
  results <- read_results(study)
  again <- quiet_rerun(study, "sample_of_n5", c(3, 7))
  expected <- results[results$dataset %in% c(3, 7), ]
  expect_equal(again$results, expected, ignore_attr = "row.names")
  expect_named(again$data, c("3", "7"))
  expect_identical(
    again$compared$method,
    rep(c("mean", "the median"), each = 2)
  )
  expect_identical(again$compared$compared, rep("the same", 4))
  one <- quiet_rerun(study, "sample_of_n5", 3, method = "the median")
  expect_identical(one$results$method, "the median")
  expect_identical(one$data, again$data["3"])
  expect_error(
    rerun_datasets(study, "sample_of_n5", 3, method = "mode"),
    "has no method \"mode\""
  )
  expect_error(
    read_batch(study, "sample_of_n5", 1),
    "Give the `method`: \"mean\" or \"the median\""
  )
})

test_that("methods that do not fit the study are refused", {
  refused <- function(why, ...) {
    said <- expect_error(read_study(local_compare(...)), "cannot be read")
    expect_match(conditionMessage(said$parent), why)
  }
  refused("'compared' not found", change("compared <-", "others <-"))
  refused("have the same name", change("`the median`", "Mean"))
  refused("cannot be called `method`", design = "n = 5, .label_method = 5")
  refused(
    "needs an argument `method`",
    change("function(data, method)", "function(data)")
  )
  refused(
    "a list of functions",
    change("compared <- list(", "compared <- c(1, ")
  )
  refused("a list of functions", change("mean = function", "function"))
  expect_named(
    read_study(local_compare())$arguments,
    c("sample_of_n5/mean", "sample_of_n5/the-median")
  )
})

test_that("a smoke test goes through every method", {
  expect_message(run_simulations(local_compare(), mode = "smoke"), "fake: fine")
})

test_that("the next round starts when one method is back, and the results stay the same", {
  # the second method is slow; the target is out of reach after the first round
  with_time <- function(seconds) {
    code <- change(
      "value <- method(data)",
      "started <- as.numeric(Sys.time())\n  value <- method(data)"
    )
    code <- sub(
      "first = data[1]",
      "started, ended = as.numeric(Sys.time())",
      code,
      fixed = TRUE
    )
    sub(
      "median(x) +",
      sprintf("{ Sys.sleep(%s); median(x) } +", seconds),
      code,
      fixed = TRUE
    )
  }
  stopping <- "precision_measure = measure_mcse(0.05), first_datasets = 15, batch = 5"
  study <- local_compare(with_time(0.1), stopping = stopping)
  progress <- quiet_run(study, workers = 2)
  expect_identical(progress$status, c("done", "done"))
  results <- read_results(study)
  expect_gt(max(results$dataset), 15) # there was a second round
  first_round <- results$dataset <= 15
  expect_lt(min(results$started[!first_round]), max(results$ended[first_round]))

  one_by_one <- local_compare(with_time(0), stopping = stopping)
  expect_equal(quiet_run(one_by_one)$asked_for, progress$asked_for)
  columns <- c("method", "dataset", "value")
  expect_equal(read_results(one_by_one)[columns], results[columns])
})

test_that("a run that stops in between goes on to the same results", {
  study <- local_compare()
  quiet_run(study, budget = 1e-12)
  progress <- quiet_run(study)
  whole <- local_compare()
  expect_equal(progress$asked_for, quiet_run(whole)$asked_for)
  expect_equal(read_results(study), read_results(whole))
})

test_that("a measure sees one method at a time, and the least precise one decides", {
  code <- paste(
    compare_code,
    "
    one_method <- function(results) {
      stopifnot(length(unique(results$method)) == 1)
      stopifnot(!anyDuplicated(results$dataset))
      sd(results$value) / sqrt(nrow(results))
    }"
  )
  own <- local_compare(
    code,
    stopping = "precision_measure = create_measure(one_method)(0.1), first_datasets = 10, batch = 5"
  )
  ready <- local_compare(
    code,
    stopping = "precision_measure = measure_mcse(0.1), first_datasets = 10, batch = 5"
  )
  progress <- quiet_run(own)
  expect_identical(progress$status, c("done", "done"))
  decided <- c("asked_for", "precision")
  expect_equal(progress[decided], quiet_run(ready)[decided])
  results <- read_results(own)
  each <- vapply(
    split(results$value, results$method),
    function(x) sd(x) / sqrt(length(x)),
    1
  )
  expect_equal(progress$precision, rep(max(each), 2))
})

test_that("the data and the analysis each get their own arguments", {
  code <- change("function(data, method)", "function(data, method, times)")
  code <- sub("function(n)", "function(n, times)", code, fixed = TRUE)
  code <- sub("<- method(data)", "<- times * method(data)", code, fixed = TRUE)
  design <- "n = 5, times = 3"
  analyse <- "create_analysis(centre, .from_generate = 'times')"
  study <- local_compare(code, design, analyse = analyse)
  one <- quiet_rerun(study, "sample_of_n5_times3", 3)
  expect_length(one$data[["3"]], 5)
  expect_equal(one$results$value[1], 3 * mean(one$data[["3"]]))

  refused <- function(from, to, why) {
    code <- sub(from, to, code, fixed = TRUE)
    study <- local_compare(code, design, analyse = analyse)
    said <- expect_error(read_study(study), "cannot be read")
    expect_match(conditionMessage(said$parent), why)
  }
  refused(
    "function(n, times)",
    "function(n, times, method)",
    "must not depend on `method`"
  )
  refused(
    "function(data, method",
    "function(x, method",
    "needs an argument `data`"
  )
  refused("function(n, times)", "function(n)", "has no argument `times`")
})

test_that("datasets that were asked for early do not run when they are not needed", {
  # dataset 3 makes the mean not precise enough, so it asks for more. Then the
  # median fails on that one, so it counts for none, and only dataset 11 is
  # needed. The first method takes longest, but its early batches wait for the
  # last one of the second method
  code <- sub(
    "mean(x)",
    "{ Sys.sleep(0.02); mean(x) }",
    compare_code,
    fixed = TRUE
  )
  code <- sub(
    "median(x) +",
    "(if (x[1] > 10) stop('odd') else median(x)) +",
    code,
    fixed = TRUE
  )
  code <- sub(
    "(n) rnorm(n)",
    "(n, dataset) rnorm(n) + 20 * (dataset == 3)",
    code,
    fixed = TRUE
  )
  code <- paste(
    code,
    "not_odd <- function(results) if (max(results$value) > 5) 0.1 else 0.01",
    sep = "\n"
  )
  study <- local_compare(
    code,
    stopping = "precision_measure = create_measure(not_odd)(0.07), first_datasets = 10, batch = 5"
  )
  progress <- quiet_run(study)
  expect_identical(progress$status, c("done", "done"))
  expect_equal(progress$asked_for, c(10, 10))
  # with datasets 11 to 15 for both, and not 16 to 25 for the mean
  expect_length(saved_files(study), 6)
})

test_that("a method that is added later also runs the datasets where another failed", {
  study <- local_compare(
    change("mean(x),", "if (x[1] > 0.5) stop('no fit') else mean(x),"),
    stopping = "precision_measure = measure_count(12), batch = 4"
  )
  quiet_run(study, max_failed_datasets = 50)
  change_study(study, "compared <- list(", "compared <- list(first = min,")
  quiet_run(study, max_failed_datasets = 50)
  results <- read_results(study)
  by_method <- split(results, results$method)
  expect_gt(sum(!is.na(by_method$mean$error)), 0)
  expect_identical(by_method$first$dataset, by_method$mean$dataset)
  expect_false(anyNA(by_method$first$value))
})
