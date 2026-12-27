## Two methods on the same made-up data. The second draws random numbers of its own
compare_code <- "
compared <- list(
  mean = function(x) mean(x),
  `the median` = function(x) median(x) + rnorm(1, sd = 0.01)
)
sample_of <- function(n) rnorm(n)
centre <- function(data, method) {
  value <- method(data)
  list(measured = data.frame(value), other = data.frame(first = data[1]))
}
summarise_study <- function(results) aggregate(value ~ method, results, mean)
"
compare_plan <- "generate,analyse,arg_n,methods,target_type,target,first,batch
sample_of,centre,5,compared,mcse,0.1,10,5"

compare <- function(code = compare_code, plan = compare_plan) fake_project(plan, code)
change <- function(from, to) sub(from, to, compare_code, fixed = TRUE)

test_that("every method runs on its own, on the same data, and they are measured together", {
  plan <- compare()
  progress <- quiet_run(plan)
  expect_identical(progress$method, c("mean", "the median"))
  expect_identical(progress$status, c("done", "done"))
  expect_equal(progress$asked_for[1], progress$asked_for[2])
  expect_true(all(startsWith(saved_files(plan), "fake/sample_of_n5/")))
  expect_setequal(
    dirname(saved_files(plan)),
    c("fake/sample_of_n5/mean", "fake/sample_of_n5/the-median")
  )

  results <- read_results(plan)
  by_method <- split(results, results$method)
  expect_identical(by_method[[1]]$first, by_method[[2]]$first)
  expect_identical(by_method[[1]]$dataset, by_method[[2]]$dataset)
  # the precision of the one that is least precise
  mcse <- vapply(by_method, function(one) sd(one$value) / sqrt(nrow(one)), 1)
  expect_equal(progress$precision, rep(max(mcse), 2))
  expect_equal(nrow(summarise_plan(plan)), 2)
  file <- file.path(project_of(plan), "results", "per_dataset", "fake.csv")
  expect_true("method" %in% names(read.csv(file)))
})

test_that("a dataset that fails with one method counts for none", {
  plan <- compare(
    change("mean(x),", "if (x[1] > 1) stop('no fit') else mean(x),"),
    sub("mcse,0.1,10,5", "count,12,,4", compare_plan)
  )
  progress <- quiet_run(plan, max_failed = 50)
  expect_gt(progress$failed[1], 0)
  expect_equal(progress$failed[2], 0)
  results <- read_results(plan)
  by_method <- split(results$dataset, results$method)
  expect_identical(by_method[[1]], by_method[[2]])
  expect_length(by_method[[1]], 12)
  expect_true(all(results$first <= 1))
})

test_that("a new or changed method says nothing about the others; other changes do", {
  plan <- compare()
  asked <- quiet_run(plan)$asked_for[1]
  before <- snapshot(plan)
  old <- grep("asked_for", names(before), invert = TRUE, value = TRUE)
  write_code(project_of(plan), change("mean(x),", "mean(x), half = function(x) mean(x) / 2,"))
  progress <- quiet_run(plan)
  expect_identical(progress$method, c("mean", "half", "the median"))
  expect_equal(progress$asked_for, rep(asked, 3))
  expect_identical(snapshot(plan)[old], before[old])
  results <- read_results(plan)
  first <- split(results$first, results$method)
  expect_identical(first$half, first$mean)

  changed <- function(from, to) {
    write_code(project_of(plan), change(from, to))
    error <- conditionMessage(tryCatch(quiet_run(plan), error = identity))
    sum(grepl("^  fake/", strsplit(error, "\n")[[1]]))
  }
  expect_equal(changed("sd = 0.01", "sd = 0.02"), 1) # only that method
  expect_equal(changed("<- method(data)", "<- 2 * method(data)"), 2)
  expect_equal(changed("rnorm(n)", "rexp(n)"), 2)
})

test_that("one dataset can be run again with all methods or one", {
  plan <- compare()
  quiet_run(plan)
  results <- read_results(plan)
  one <- run_one(plan, "sample_of_n5", 3)
  expect_identical(one$results$method, c("mean", "the median"))
  expect_equal(one$results$value, results$value[results$dataset == 3])
  expect_equal(nrow(run_one(plan, "sample_of_n5", 3, method = "mean")$results), 1)
  expect_error(run_one(plan, "sample_of_n5", 3, method = "mode"), "has no method mode")
  expect_error(read_batch(plan, "sample_of_n5", 1), "Give the `method`: mean, the median")
  batch <- read_batch(plan, "sample_of_n5", 1, "the median")
  expect_identical(rerun_batch(plan, "sample_of_n5", 1, "the median")$results, batch$results)
})

test_that("a plan with methods that do not fit the study is refused", {
  expect_error(
    read_study(compare(sub("compared <-", "others <-", compare_code))),
    "needs `compared`"
  )
  same <- change("`the median`", "Mean")
  expect_error(read_study(compare(same)), "the same name")
  plan <- sub("arg_n", "label_method", compare_plan)
  expect_error(read_study(compare(plan = plan)), "no other column can be that")
  no_argument <- change("function(data, method)", "function(data)")
  expect_error(read_study(compare(no_argument)), "has an argument method")
  names_only <- change("compared <- list(", "compared <- c(1, ")
  expect_error(read_study(compare(names_only)), "a list of functions")
  expect_named(read_study(compare())$arguments, c("sample_of_n5/mean", "sample_of_n5/the-median"))
  made <- create_plan("sample_of", "centre", arg_n = 5, methods = "compared", target = 4)
  expect_named(
    made,
    c("generate", "analyse", "arg_n", "methods", "target_type", "target", "batch")
  )
})

test_that("a dry run goes through every method", {
  expect_message(tables <- dry_run(compare()), "fake: fine")
  expect_equal(nrow(tables$fake), 2)
})

test_that("the next round starts when one method is back, and the results stay the same", {
  # the second method is slow; the target is out of reach after the first round
  with_time <- function(seconds) {
    code <- change(
      "value <- method(data)",
      "started <- as.numeric(Sys.time())\n  value <- method(data)"
    )
    code <- sub("first = data[1]", "started, ended = as.numeric(Sys.time())", code, fixed = TRUE)
    sub("median(x) +", sprintf("{ Sys.sleep(%s); median(x) } +", seconds), code, fixed = TRUE)
  }
  plan_file <- sub("mcse,0.1,10,5", "mcse,0.05,15,5", compare_plan)
  plan <- compare(with_time(0.1), plan_file)
  progress <- quiet_run(plan, workers = 2)
  expect_identical(progress$status, c("done", "done"))
  results <- read_results(plan)
  expect_gt(max(results$dataset), 15) # there was a second round
  first_round <- results$dataset <= 15
  early <- min(results$started[!first_round & results$method == "mean"])
  expect_lt(early, max(results$ended[first_round & results$method != "mean"]))

  one_by_one <- compare(with_time(0), plan_file)
  expect_equal(quiet_run(one_by_one)$asked_for, progress$asked_for)
  columns <- c("method", "dataset", "value")
  expect_equal(read_results(one_by_one)[columns], results[columns])
})

test_that("a run that stops in between goes on to the same results", {
  plan <- compare()
  quiet_run(plan, budget = 1e-12)
  progress <- quiet_run(plan)
  whole <- compare()
  expect_equal(progress$asked_for, quiet_run(whole)$asked_for)
  expect_equal(read_results(plan), read_results(whole))
})

test_that("a measure that needs all methods waits for them", {
  code <- paste(
    compare_code,
    "
    difference <- function(results, target) {
      by_method <- split(results$value, results$method)
      stopifnot(length(by_method) == 2)
      n <- length(by_method[[1]])
      mcse <- sd(by_method[[1]] - by_method[[2]]) / sqrt(n)
      data.frame(precision = mcse, target, needed = datasets_needed(mcse, target, n))
    }"
  )
  progress <- quiet_run(compare(code, sub("mcse,0.1", "difference,0.05", compare_plan)))
  expect_identical(progress$status, c("done", "done"))
})

test_that("the data and the analysis each get their own arguments", {
  code <- change("function(data, method)", "function(data, method, times)")
  code <- sub("<- method(data)", "<- times * method(data)", code, fixed = TRUE)
  plan <- sub("arg_n,", "arg_n,arg_times,", sub("centre,5,", "centre,5,3,", compare_plan))
  one <- run_one(compare(code, plan), "sample_of_n5_times3", 3)
  expect_length(one$data, 5)
  expect_equal(one$results$value[1], 3 * mean(one$data))

  refused <- function(from, to, why) {
    expect_error(read_study(compare(sub(from, to, code, fixed = TRUE), plan)), why)
  }
  refused("function(n)", "function(n, method)", "must not depend on `method`")
  refused("function(data, method", "function(x, method", "needs an argument data")
  refused(", times)", ")", "neither function has an argument times")
})

test_that("datasets that were asked for early do not run when they are not needed", {
  # per method 0.1, which is not enough; with both 0.05
  code <- paste(
    compare_code,
    "pooled <- function(results, target) {
      data.frame(precision = 1 / nrow(results), target, needed = 15)
    }"
  )
  plan <- compare(code, sub("mcse,0.1", "pooled,0.07", compare_plan))
  progress <- quiet_run(plan)
  expect_identical(progress$status, c("done", "done"))
  expect_equal(progress$asked_for, c(10, 10))
  expect_length(saved_files(plan), 4)
})

test_that("with only the first round, no method starts early", {
  plan <- compare(plan = sub("mcse,0.1", "mcse,0.01", compare_plan))
  progress <- quiet_run(plan, first_round_only = TRUE)
  expect_identical(progress$status, c("needs more", "needs more"))
  expect_length(saved_files(plan), 4)
})

test_that("a task keeps the datasets it was asked for, unless the target has changed", {
  folder <- withr::local_tempdir()
  row <- list(target_type = "mcse", target = 0.1, first = 10)
  task <- list(row = row, folder = folder)
  asked <- data.frame(datasets = 25, target_type = "mcse", target = 0.1)
  expect_equal(wanted_so_far(task, asked, to_run = TRUE), 10) # its batches were deleted
  save_batch("one", batch_file(folder, 1))
  expect_equal(wanted_so_far(task, asked, to_run = TRUE), 25)
  expect_equal(wanted_so_far(task, transform(asked, target = NA), to_run = TRUE), 25)
  other <- transform(asked, target = 0.3)
  expect_equal(wanted_so_far(task, other, to_run = TRUE), 10)
  expect_equal(wanted_so_far(task, other, to_run = FALSE), 25) # reading changes nothing
  task$row <- list(target_type = "count", target = 7)
  expect_equal(wanted_so_far(task, asked, to_run = TRUE), 7)
})
