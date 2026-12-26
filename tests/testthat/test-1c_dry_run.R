quiet_dry_run <- function(...) suppressMessages(dry_run(...))
says <- function(code) paste(testthat::capture_messages(try(code, silent = TRUE)), collapse = "")
random <- function(n) rnorm(1)

test_that("a study without problems gives its tables, and nothing in the project changes", {
  plan <- fake_project()
  before <- list.files(project_of(plan), recursive = TRUE)
  tables <- quiet_dry_run(plan)
  expect_named(tables, "fake")
  expect_equal(tables$fake$n, 1:2)
  expect_identical(list.files(project_of(plan), recursive = TRUE), before)
})

test_that("the stand-ins take the place of a study's functions, and of a package's", {
  slow <- sub("rnorm(1, sd = n)", "stop('too slow')", fake_code, fixed = TRUE)
  plan <- fake_project(code = slow)
  expect_error(quiet_dry_run(plan), "problem in fake")
  expect_named(quiet_dry_run(plan, replace = list(draw = random)), "fake")

  tables <- quiet_dry_run(
    fake_project(),
    replace = list(rnorm = function(n, sd) 100 + stats::runif(1))
  )
  expect_true(all(tables$fake$value > 100))
})

test_that("every task gets the datasets asked for, whatever its target", {
  plan <- "arg_n,target_type,first,batch,target\n1,mcse,1000,500,0.001\n2,count,,300,900"
  code <- sub("aggregate(value ~ n, results, mean)", "table(results$task)", fake_code, fixed = TRUE)
  counts <- quiet_dry_run(fake_project(plan, code), datasets = 3)$fake
  expect_equal(as.vector(counts), c(3, 3))
})

test_that("it says what is wrong, and tries the other studies too", {
  good <- fake_project(name = "good")
  fails <- fake_project(code = failing("dataset == 2"), name = "fails")
  tables <- fake_project(
    code = sub(
      "aggregate(value ~ n, results, mean)",
      "stop('no table')",
      fake_code,
      fixed = TRUE
    ),
    name = "tables"
  )
  arguments <- fake_project(
    "arg_m,target_type,first,batch,target\n1,mcse,10,5,1",
    name = "arguments"
  )
  precision <- fake_project(
    code = sub("sd(results$value) / sqrt(nrow(results))", "NA", fake_code, fixed = TRUE),
    name = "precision"
  )
  said <- says(dry_run(fails, tables, arguments, precision, good))
  expect_match(said, "fails: number_n1: no fit")
  expect_match(said, "tables: summarise_study(): no table", fixed = TRUE)
  expect_match(said, "arguments: number_m1: neither function has an argument m")
  expect_match(said, "precision: number_n1: .*no usable precision")
  expect_match(said, "good: fine")
  expect_error(quiet_dry_run(good, fails, tables), "problem in fails, tables")
})

test_that("a dataset that is not the same again is a problem", {
  code <- sub(
    "rnorm(1, sd = n)",
    "as.numeric(Sys.time()) %% 1000 * 1000",
    fake_code,
    fixed = TRUE
  )
  expect_match(says(dry_run(fake_project(code = code))), "does not give the same results")
})

test_that("it works with a worker", {
  skip_on_cran()
  expect_named(
    quiet_dry_run(fake_project(), replace = list(draw = random), workers = 1),
    "fake"
  )
})

test_that("it checks its arguments", {
  plan <- fake_project()
  expect_error(dry_run(), "at least one study")
  expect_error(dry_run(plan, datasets = 1), "2 or more")
  expect_error(dry_run(plan, replace = list(function(n) 1)), "each with the name")
  expect_error(dry_run(plan, replace = list(draw = 1)), "each with the name")
  expect_message(dry_run(plan, replace = list(no_such = random)), "Not used.*no_such")
})
