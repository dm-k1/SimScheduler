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
    mcse <- function(results, target) {
      stopifnot(nrow(results) >= 10)
      data.frame(precision = 0, target, needed = 0)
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
    "if (n == 1 && dataset == 3) return('text')"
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
    mcse <- function(results, target) data.frame(precision = 0, target, needed = 0)"
    )
  )
  expect_equal(quiet_run(plan)$asked_for, c(10, 10))
})

test_that("a measuring function that fails or gives no MCSE never counts as done", {
  status_with <- function(body, plan = fake_plan) {
    quiet_run(fake_project(
      plan,
      paste(fake_code, "\nmcse <- function(results, target)", body)
    ))$status[1]
  }
  expect_match(status_with("stop('oops')"), "set aside: oops")
  expect_match(status_with("NA_real_"), "no usable precision")
  expect_match(status_with("'0.1'"), "no usable precision")
  expect_match(status_with("NULL"), "no usable precision")
  expect_match(status_with("data.frame(precision = 1, target)"), "no usable precision")
  no_number <- "data.frame(precision = 1, target, needed = NA_real_)"
  expect_match(status_with(no_number), "no usable precision")
})

test_that("the package measures the MCSE of every mean itself", {
  code <- "
    number <- function(n) rnorm(2, sd = c(1, 3))
    as_it_is <- function(data) {
      list(
        measured = data.frame(which = c('a', 'b'), value = data, right = TRUE),
        other = data.frame(noise = rnorm(2, sd = 100))
      )
    }"
  plan <- fake_project("arg_n,target_type,target,first,batch\n1,mcse,0.5,10,5", code)
  progress <- quiet_run(plan)
  results <- read_results(plan)
  sds <- tapply(results$value, results$which, sd)
  expect_equal(progress$precision, max(sds) / sqrt(progress$asked_for)) # b's, and not the noise
  expect_lte(progress$precision, 0.5)

  results <- data.frame(task = "t", dataset = 1:20, covered = TRUE, value = 1:20)
  now <- mcse_of_means(results, 0.5, c("covered", "value"))
  mcse <- c(mcse_proportion(rep(TRUE, 20)), sd(1:20) / sqrt(20))
  expect_equal(now$precision, mcse)
  expect_equal(now$needed, datasets_needed(mcse, 0.5, 20))
  expect_error(mcse_of_means(results, 0.5, "task"), "no column with numbers")
  expect_error(mcse_of_means(rbind(results, results), 0.5, "value"), "several numbers for one mean")
})

test_that("1 and 0 are measured as TRUE and FALSE are", {
  covered <- function(value) {
    code <- sprintf(
      "number <- function(n) runif(1) < 0.99
      as_it_is <- function(data) list(measured = data.frame(covered = %s))",
      value
    )
    quiet_run(fake_project("arg_n,target_type,target,first,batch\n1,mcse,0.03,10,10", code))
  }
  numbers <- covered("as.numeric(data)")
  same <- c("asked_for", "precision")
  expect_equal(numbers[same], covered("data")[same])
  expect_gt(numbers$asked_for, 10)
})

test_that("it says which column has missing values", {
  code <- "
    number <- function(n) rnorm(1)
    as_it_is <- function(data) list(measured = data.frame(value = if (data > 0) data else NA))
  "
  plan <- "arg_n,target_type,target,first,batch\n1,mcse,0.1,10,5"
  expect_match(quiet_run(fake_project(plan, code))$status, "missing .* in the column value")
})
