## Two methods on the same made-up data. The second draws random numbers of its own
compare_code <- "
compared <- c('mean', 'the median')
centre <- function(n, method) {
  data <- rnorm(n)
  value <- if (method == 'mean') mean(data) else median(data) + rnorm(1, sd = 0.01)
  list(measured = data.frame(value), other = data.frame(first = data[1]), data = data)
}
summarise_study <- function(results) aggregate(value ~ method, results, mean)
"
compare_plan <- "function_name,arg_n,methods,target_type,target,first,batch
centre,5,compared,mcse,0.1,10,5"

compare <- function(code = compare_code, plan = compare_plan) fake_project(plan, code)
with_code <- function(code) sub("data <- rnorm(n)", code, compare_code, fixed = TRUE)

test_that("every method runs on its own, on the same data, and they are measured together", {
  plan <- compare()
  progress <- quiet_run(plan)
  expect_identical(progress$method, c("mean", "the median"))
  expect_identical(progress$status, c("done", "done"))
  expect_equal(progress$asked_for[1], progress$asked_for[2])
  expect_true(all(startsWith(saved_files(plan), "fake/centre_n5/")))
  expect_setequal(
    dirname(saved_files(plan)),
    c("fake/centre_n5/mean", "fake/centre_n5/the-median")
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
  # and with workers, the same numbers
  other <- compare()
  quiet_run(other, workers = 2)
  expect_equal(read_results(other), results)
})

test_that("a dataset that fails with one method counts for none", {
  plan <- compare(
    with_code("data <- rnorm(n); if (method == 'mean' && data[1] > 1) stop('no fit')"),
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

test_that("a new method gets the datasets the others have, and only that one runs", {
  plan <- compare()
  asked <- quiet_run(plan)$asked_for[1]
  before <- snapshot(plan)
  code <- sub("'the median')", "'the median', 'also')", compare_code, fixed = TRUE)
  write_code(project_of(plan), code)
  progress <- quiet_run(plan)
  expect_equal(progress$asked_for, rep(asked, 3))
  old <- grep("asked_for", names(before), invert = TRUE, value = TRUE)
  expect_identical(snapshot(plan)[old], before[old])
  results <- read_results(plan)
  expect_identical(results$first[results$method == "also"], results$first[results$method == "mean"])
})

test_that("one dataset can be run again with all methods or one", {
  plan <- compare()
  quiet_run(plan)
  results <- read_results(plan)
  one <- run_one(plan, "centre_n5", 3)
  expect_identical(one$results$method, c("mean", "the median"))
  expect_equal(one$results$value, results$value[results$dataset == 3])
  expect_equal(nrow(run_one(plan, "centre_n5", 3, method = "mean")$results), 1)
  expect_error(run_one(plan, "centre_n5", 3, method = "mode"), "has no method mode")
  expect_error(read_batch(plan, "centre_n5", 1), "Give the `method`: mean, the median")
  batch <- read_batch(plan, "centre_n5", 1, "the median")
  expect_identical(rerun_batch(plan, "centre_n5", 1, "the median")$results, batch$results)
})

test_that("a plan with methods that do not fit the study is refused", {
  expect_error(
    read_study(compare(sub("compared <-", "others <-", compare_code))),
    "needs `compared`"
  )
  same <- sub("'the median')", "'Mean')", compare_code, fixed = TRUE)
  expect_error(read_study(compare(same)), "the same name")
  plan <- sub("arg_n", "label_method", compare_plan)
  expect_error(read_study(compare(plan = plan)), "no other column can be that")
  no_argument <- sub("function(n, method)", "function(n)", compare_code, fixed = TRUE)
  expect_error(read_study(compare(no_argument)), "has no argument method")
  expect_named(read_study(compare())$arguments, c("centre_n5/mean", "centre_n5/the-median"))
  made <- create_plan("centre", arg_n = 5, methods = "compared", target = 4)
  expect_named(made, c("function_name", "arg_n", "methods", "target_type", "target", "batch"))
})

test_that("a dry run goes through every method", {
  expect_message(tables <- dry_run(compare()), "fake: fine")
  expect_equal(nrow(tables$fake), 2)
})

test_that("the next round starts when one method is back, and the results stay the same", {
  # the second method is slow; the target is out of reach after the first round
  slow <- function(seconds) {
    sprintf(
      "data <- rnorm(n); started <- as.numeric(Sys.time())
       if (method != 'mean') Sys.sleep(%s)",
      seconds
    )
  }
  with_time <- function(seconds) {
    code <- with_code(slow(seconds))
    sub(
      "first = data[1])",
      "started, ended = as.numeric(Sys.time()))",
      code,
      fixed = TRUE
    )
  }
  plan_file <- sub("mcse,0.1,10,5", "mcse,0.1,15,5", compare_plan)
  plan <- compare(with_time(0.1), plan_file)
  progress <- quiet_run(plan, workers = 2)
  expect_identical(progress$status, c("done", "done"))
  results <- read_results(plan)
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
    difference <- function(results) {
      by_method <- split(results$value, results$method)
      stopifnot(length(by_method) == 2)
      sd(by_method[[1]] - by_method[[2]]) / sqrt(length(by_method[[1]]))
    }"
  )
  progress <- quiet_run(compare(code, sub("mcse,0.1", "difference,0.05", compare_plan)))
  expect_identical(progress$status, c("done", "done"))
})

## The same with the data, the analysis and every method apart
apart_code <- "
compared <- list(
  mean = function(x) mean(x),
  `the median` = function(x) median(x) + rnorm(1, sd = 0.01)
)
sample_of <- function(n) rnorm(n)
centre <- function(data, method, times) {
  value <- times * method(data)
  list(measured = data.frame(value), other = data.frame(first = data[1]))
}
summarise_study <- function(results) aggregate(value ~ method, results, mean)
"
apart_plan <- "generate,analyse,arg_n,arg_times,methods,target_type,target,first,batch
sample_of,centre,5,1,compared,mcse,0.1,10,5"
change <- function(from, to) sub(from, to, apart_code, fixed = TRUE)

test_that("data and analysis can be two functions, with a function per method", {
  plan <- fake_project(apart_plan, apart_code, complete = FALSE)
  progress <- quiet_run(plan)
  expect_identical(progress$status, c("done", "done"))
  expect_identical(progress$task[1], "sample_of_n5_times1")
  results <- read_results(plan)
  first <- split(results$first, results$method)
  expect_identical(first[[1]], first[[2]])
  one <- run_one(plan, progress$task[1], 3)
  expect_length(one$data, 5)
  expect_equal(one$results$value, results$value[results$dataset == 3])
  expect_equal(one$results$value[1], mean(one$data))
  other <- fake_project(apart_plan, apart_code, complete = FALSE)
  quiet_run(other, workers = 2)
  expect_equal(read_results(other), results)
  expect_message(dry_run(plan, replace = list(sample_of = function(n) rexp(n))), "fine")
})

test_that("a new or changed method says nothing about the others; other changes do", {
  plan <- fake_project(apart_plan, apart_code, complete = FALSE)
  quiet_run(plan)
  before <- snapshot(plan)
  old <- grep("asked_for", names(before), invert = TRUE, value = TRUE)
  write_code(
    project_of(plan),
    change(
      "mean = function(x) mean(x),",
      "mean = function(x) mean(x), largest = function(x) max(x),"
    )
  )
  expect_identical(quiet_run(plan)$method, c("mean", "largest", "the median"))
  expect_identical(snapshot(plan)[old], before[old])

  stops <- function(from, to) {
    write_code(project_of(plan), change(from, to))
    expect_error(quiet_run(plan))
    strsplit(conditionMessage(tryCatch(quiet_run(plan), error = identity)), "\n")[[1]]
  }
  changed <- function(lines) sum(grepl("^  fake/", lines))
  expect_equal(changed(stops("sd = 0.01", "sd = 0.02")), 1) # only that method
  expect_equal(changed(stops("times * method", "2 * times * method")), 2)
  expect_equal(changed(stops("rnorm(n)", "rexp(n)")), 2)
})

test_that("a data and an analysis function that do not fit the plan are refused", {
  refused <- function(code, plan = apart_plan) {
    conditionMessage(tryCatch(
      read_study(fake_project(plan, code, complete = FALSE)),
      error = identity
    ))
  }
  expect_match(
    refused(change("sample_of <- function(n)", "sample_of <- function(n, method)")),
    "must not depend on `method`"
  )
  expect_match(
    refused(change("function(data, method, times)", "function(x, method, times)")),
    "needs an argument data"
  )
  expect_match(refused(change(", times)", ")")), "neither function has an argument times")
  expect_match(refused(change("compared <- list(", "compared <- c(1, ")), "a list of functions")
  expect_match(
    refused(apart_code, sub("analyse", "label_analysis", apart_plan)),
    "or both generate and analyse"
  )
  made <- create_plan(
    generate = "sample_of",
    analyse = "centre",
    arg_n = 5,
    target = 2
  )
  expect_named(
    made,
    c("generate", "analyse", "arg_n", "target_type", "target", "batch")
  )
})
