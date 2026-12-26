test_that("failed datasets do not count: others take their place, and the error is saved", {
  plan <- fake_project(
    "n,precision_measure,first,batch\n1,none,6,3",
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
    "n,precision_measure,first,batch\n1,none,20,2\n2,none,4,2",
    failing("condition$n == 1")
  )
  progress <- quiet_run(plan, max_failed = 3)
  expect_match(progress$status[1], "set aside: too many")
  expect_identical(progress$status[2], "done")
  expect_equal(progress$failed[1], 4) # its other batches did not run
})

test_that("failed datasets are run again only when asked", {
  flag <- tempfile()
  code <- failing(sprintf("dataset == 2 && !file.exists('%s')", flag))
  plan <- fake_project("n,precision_measure,first,batch\n1,none,4,2", code)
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
  code <- sub(
    "value = data",
    paste(
      "value = if (condition$n == 1 && dataset == 3) 'text' else data"
    ),
    fake_code,
    fixed = TRUE
  )
  plan <- fake_project(code = code)
  progress <- quiet_run(plan)
  expect_match(progress$status[1], "set aside: .*combine")
  expect_identical(progress$status[2], "done")
  expect_length(read_batch(plan, "number_n1", 1)$results, 5)
})

test_that("a study cannot use the names of the columns SimScheduler adds", {
  code <- sub("data.frame(n", "data.frame(dataset = 'iris', n", fake_code, fixed = TRUE)
  plan <- fake_project(code = code)
  expect_match(quiet_run(plan)$status, "too many datasets failed")
  expect_match(read_batch(plan, "number_n1", 1)$datasets$error, "SimScheduler adds these")
  # without any result, the study can still be read
  expect_equal(nrow(suppressWarnings(read_results(plan))), 0)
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
  expect_match(
    status_with("0.1", "n,precision_measure,first,batch\n1,mcse,2,2"),
    "there is no target"
  )
})
