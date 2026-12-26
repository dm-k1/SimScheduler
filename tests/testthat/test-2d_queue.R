test_that("failed datasets do not count: others take their place, and the error is saved", {
  plan <- fake_project(
    "arg_n,target_type,target,batch\n1,count,6,3",
    failing("dataset %in% c(2, 7)")
  )
  progress <- quiet_run(plan)
  expect_identical(progress$status, "done")
  expect_equal(progress$failed, 2)
  expect_equal(read_results(plan)$dataset, c(1, 3, 4, 5, 6, 8))
  expect_match(read_batch(plan, "number_n1", 1)$datasets$error[2], "no fit")
})

test_that("a task is not measured before it has its first number of successful datasets", {
  code <- paste(
    failing("dataset <= 2"),
    "
    mcse <- function(results) {
      stopifnot(nrow(results) >= 10)
      0
    }"
  )
  progress <- quiet_run(fake_project(code = code))
  expect_identical(progress$status, c("done", "done"))
  expect_equal(progress$asked_for, c(10, 10))
})

test_that("a task with too many failures is set aside and the others go on", {
  plan <- fake_project(
    "arg_n,target_type,target,batch\n1,count,20,2\n2,count,4,2",
    failing("n == 1")
  )
  progress <- quiet_run(plan, max_failed = 3)
  expect_match(progress$status[1], "set aside: too many")
  expect_identical(progress$status[2], "done")
  expect_equal(progress$failed[1], 4) # its other batches did not run
})

test_that("failed datasets are run again only when asked", {
  flag <- tempfile()
  code <- failing(sprintf("dataset == 2 && !file.exists('%s')", flag))
  plan <- fake_project("arg_n,target_type,target,batch\n1,count,4,2", code)
  quiet_run(plan)
  expect_equal(read_results(plan)$dataset, c(1, 3, 4, 5))
  file.create(flag)
  before <- saved_files(plan)
  quiet_run(plan)
  expect_identical(saved_files(plan), before)
  expect_equal(quiet_run(plan, retry_failed = TRUE)$failed, 0)
  expect_equal(read_results(plan)$dataset, 1:4)
  expect_equal(quiet_run(plan)$failed, 0)
})

test_that("results that do not fit in one table are saved, and only their group is set aside", {
  code <- with_number(
    "if (n == 1 && dataset == 3) return(list(measured = data.frame(value = 'text')))"
  )
  plan <- fake_project(code = code)
  progress <- quiet_run(plan)
  expect_match(progress$status[1], "set aside: .*combine")
  expect_identical(progress$status[2], "done")
  expect_length(read_batch(plan, "number_n1", 1)$results, 5)
})

test_that("a task whose folder was deleted starts again from its first datasets", {
  plan <- fake_project()
  quiet_run(plan)
  folder <- file.path(project_of(plan), "batches", "fake")
  unlink(file.path(folder, c("number_n1", "number_n2")), recursive = TRUE)
  write_code(
    project_of(plan),
    paste(
      fake_code,
      "
    mcse <- function(results) 0"
    )
  )
  expect_equal(quiet_run(plan)$asked_for, c(10, 10))
})

test_that("a measuring function that fails or gives no MCSE never counts as done", {
  status_with <- function(body, plan = fake_plan) {
    quiet_run(fake_project(plan, paste(fake_code, "\nmcse <- function(results)", body)))$status[1]
  }
  expect_match(status_with("stop('oops')"), "set aside: oops")
  expect_match(status_with("NA_real_"), "no usable precision")
  expect_match(status_with("'0.1'"), "no usable precision")
  expect_match(status_with("NULL"), "no usable precision")
  expect_match(status_with("data.frame(precision = 1)"), "no usable precision")
})

test_that("the package measures the MCSE of every mean itself", {
  code <- "
    number <- function(n) {
      list(
        measured = data.frame(method = c('a', 'b'), value = rnorm(2, sd = c(1, 3)), right = TRUE),
        other = data.frame(noise = rnorm(2, sd = 100))
      )
    }"
  plan <- fake_project("arg_n,target_type,target,first,batch\n1,mcse,0.5,10,5", code)
  progress <- quiet_run(plan)
  results <- read_results(plan)
  sds <- tapply(results$value, results$method, sd)
  expect_equal(progress$precision, max(sds) / sqrt(progress$asked_for)) # b's, and not the noise
  expect_lte(progress$precision, 0.5)

  results <- data.frame(task = "t", dataset = 1:20, covered = TRUE, value = 1:20)
  expect_equal(
    unname(mcse_of(results, c("covered", "value"))),
    c(mcse_proportion(rep(TRUE, 20)), sd(1:20) / sqrt(20))
  )
  expect_error(mcse_of(results, "task"), "no column with numbers")
  expect_error(mcse_of(rbind(results, results), "value"), "several numbers for one mean")
})

test_that("a study's estimates() are measured, by a bootstrap, also as a share of themselves", {
  code <- "
    number <- function(n) {
      list(
        measured = data.frame(method = c('a', 'b'), value = rnorm(2, sd = c(1, 5))),
        other = data.frame(noise = 1:2)
      )
    }
    estimates <- function(results) {
      stopifnot(is.null(results$noise), !is.null(results$n))
      tapply(results$value, results$method, sd)
    }"
  plan <- fake_project("arg_n,target_type,target,first,batch\n1,relative_mcse,0.1,20,10", code)
  progress <- quiet_run(plan)
  expect_equal(progress$status, "done")
  expect_lte(progress$precision, 0.1)
  # the MCSE of an SD is SD / sqrt(2 n), so about 50 datasets, whatever the SD is
  expect_gte(progress$asked_for, 30)
  expect_lte(progress$asked_for, 110)

  plan <- fake_project("arg_n,target_type,target,first,batch\n1,mcse,0.9,20,10", code)
  quiet_run(plan)
  results <- read_results(plan)
  sds <- tapply(results$value, results$method, sd)
  mcse <- bootstrap_mcse(results, function(x) tapply(x$value, x$method, sd))
  expect_lte(max(mcse), 0.9)
  expect_named(mcse, names(sds))
})

test_that("a share of an estimate of 0 is never precise, unless nothing varies", {
  results <- data.frame(task = "t", dataset = 1:4, value = c(-1, 1, -1, 1))
  expect_identical(unname(mcse_of(results, "value", relative = TRUE)), Inf)
  results$value <- 0
  expect_identical(unname(mcse_of(results, "value", relative = TRUE)), 0)
})
