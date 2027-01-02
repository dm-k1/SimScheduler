test_that("the functions must take the arguments of the plan", {
  refused <- function(why, ...) {
    expect_error(opened_study(local_study(...)), why)
  }
  refused(
    "has no argument `m`",
    "m = 1",
    "precision_measure = measure_count(1), batch = 1"
  )
  refused(
    "no value for the argument `n`",
    "",
    "precision_measure = measure_count(1), batch = 1"
  )
  needs_more <- sub(
    "function(data)",
    "function(data, times)",
    fake_code,
    fixed = TRUE
  )
  refused("no value for the argument `times`", code = needs_more)
  f <- function(a, b = 1, dataset) NULL
  expect_length(lacking_values(f, "a"), 0)
  expect_identical(lacking_values(f, "b"), "a")
  expect_length(lacking_values(function(...) NULL, "a"), 0)
})

test_that("an argument is not taken for one with a longer name", {
  check <- function(fn, given) check_not_shortened(fn, given, "task")
  expect_error(
    check(function(data, n_draws = 100, ...) NULL, c("data", "n")),
    "use the argument `n` as `n_draws`"
  )
  # R does this only before the dots, and only when it has nothing else for it
  expect_null(check(function(data, ..., n_draws = 100) NULL, c("data", "n")))
  expect_null(check(
    function(data, n = 1, n_draws = 2, ...) NULL,
    c("data", "n")
  ))
  expect_null(check(function(n_draws, ...) NULL, c("n", "n_draws")))
})

test_that("a function gets the arguments that it takes, and with dots all but the dataset's number", {
  arguments <- list(n = 1, q = 2, dataset = 3)
  expect_identical(arguments_for(function(n, m) NULL, arguments), arguments[1])
  expect_identical(
    arguments_for(function(n, ...) NULL, arguments),
    arguments[1:2]
  )
  expect_identical(
    arguments_for(function(dataset, ...) NULL, arguments),
    arguments
  )
})

test_that("simulation() and write_plan() in the file of a study do nothing while it is read", {
  study <- local_study()
  quiet_run(study)
  # the whole study in one file, which also starts it
  lines <- c(
    readLines(code_file(study)),
    "write_plan('no plan', 'no_plan.csv')",
    "simulation('plan/nowhere.csv')"
  )
  writeLines(lines, code_file(study))
  withr::local_dir(project_of(study))
  expect_no_warning(read_results("fake"))
  expect_false(file.exists(file.path(project_of(study), "no_plan.csv")))
  # afterwards they work again, also when the file has an error
  writeLines("stop('a mistake')", code_file(study))
  said <- expect_error(read_results(study), "fake.R.* of the study fake cannot")
  expect_match(conditionMessage(said$parent), "a mistake")
  expect_error(simulation("plan/nowhere.csv"), "is not there")
})

test_that("the functions find the master seed, and only the study's own objects", {
  study <- planned_study()
  write("own_seed <- master_seed + 1L", code_file(study), append = TRUE)
  expect_identical(loaded_study(study, seed = 3)$functions$own_seed, 4L)
  expect_false(exists("own_seed", globalenv()))
})

test_that("a study's settings and their arguments follow from its plan", {
  tasks <- opened_study(local_study())$tasks
  expect_named(tasks, c("fake/number_n1", "fake/number_n2"))
  expect_identical(tasks[[2]]$arguments, list(n = 2))
})
