test_that("the settings are in the plan, and the same again from the CSV", {
  design <- create_design(n = 1:3)
  smoke <- list(
    rows = list(n = c(1, 3)),
    methods = c("the mean", "median"),
    batches = c(1, 2, 2)
  )
  plan <- create_plan(
    design,
    datasets_needed = 5,
    smoke = smoke,
    drop_failed = TRUE
  )
  expect_identical(plan$smoke, c("1 2 2", NA, "1 2 2"))
  expect_identical(plan$smoke_methods, rep("the mean; median", 3))
  expect_identical(plan$drop_failed, rep(TRUE, 3))
  file <- withr::local_tempfile(fileext = ".csv")
  write_plan(plan, file)
  expect_identical(read_plan(file), plan)

  number <- function(n) 1
  same <- function(data, method) NULL
  methods <- list(`the mean` = mean, median = median, other = max)
  made <- function(...) {
    simulation(..., generate = number, analyse = same, methods = methods)
  }
  planned <- made(plan = file)
  inside <- made(design, datasets_needed = 5, smoke = smoke, drop_failed = TRUE)
  expect_true(planned$drop_failed)
  expect_identical(planned$smoke$methods, smoke$methods)
  tried <- function(one) batches_to_try(one$smoke, one$design)
  expect_identical(tried(planned), tried(inside))
  expect_false(tries_all(planned))
  expect_true(tries_all(made(design, datasets_needed = 5)))
})

test_that("what is left out has no column, and a batch of three is no number", {
  design <- create_design(n = 1:2)
  plan <- create_plan(design, datasets_needed = 5)
  expect_named(plan, c("n", "datasets_needed", "batch"))
  plan <- create_plan(design, datasets_needed = 5, smoke = list(batches = 3))
  file <- withr::local_tempfile(fileext = ".csv")
  write_plan(plan, file)
  expect_identical(read_plan(file)$smoke, c("3", "3"))
  refused <- function(why, ...) {
    expect_error(create_plan(design, datasets_needed = 5, ...), why)
  }
  refused("must be a list with `rows`", smoke = TRUE)
  refused("no row of the design has `n` = 5", smoke = list(rows = list(n = 5)))
  refused("names of `methods`", smoke = list(methods = "a;b"))
  refused("`drop_failed` must be", drop_failed = NA)
  expect_error(
    create_plan(data.frame(smoke = 1), datasets_needed = 5),
    "cannot be called `smoke`"
  )
})

test_that("each row has its own batches in a smoke test", {
  study <- planned_study()
  plan <- read_plan(its_plan(study))
  plan$smoke <- c("2 1", "1 1 2")
  write_plan(plan, its_plan(study))
  said <- capture_messages(
    progress <- run_simulations(study, mode = "smoke", workers = 0)
  )
  expect_equal(progress$asked_for, c(3, 4))
  expect_equal(progress$status, c("done", "done"))
  quiet_run(study)
  used <- file.path(project_of(study), "results", "versions", "fake_plan.csv")
  expect_identical(read_plan(used), plan)
})
