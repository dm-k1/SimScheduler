quiet_smoke <- function(...) suppressMessages(run_plans(..., mode = "smoke"))
quiet_dry <- function(..., replace) {
  suppressMessages(run_plans(..., mode = "dry", replace = replace))
}
says <- function(code) {
  paste(testthat::capture_messages(try(code, silent = TRUE)), collapse = "")
}
random <- function(n) rnorm(1)

## The plan in the temporary folder, as the message names it
tried_plan <- function(said) sub('.*summarise_plan[(]"([^"]*)".*', "\\1", said)

test_that("a study without problems is fine, and nothing in the project changes", {
  plan <- fake_project()
  before <- list.files(project_of(plan), recursive = TRUE)
  said <- says(progress <- run_plans(plan, mode = "smoke"))
  expect_identical(progress$status, c("done", "done"))
  expect_equal(progress$asked_for, c(4, 4))
  expect_identical(list.files(project_of(plan), recursive = TRUE), before)
  # its tables can be looked at afterwards
  expect_match(said, "fake: fine")
  expect_equal(summarise_plan(tried_plan(said))$n, 1:2)
})

test_that("the stand-ins take the place of a study's functions, and of a package's", {
  slow <- sub("rnorm(1, sd = n)", "stop('too slow')", fake_code, fixed = TRUE)
  plan <- fake_project(code = slow)
  expect_error(quiet_smoke(plan), "problem in fake")
  expect_identical(
    quiet_dry(plan, replace = list(draw = random))$status,
    c("done", "done")
  )

  replace <- list(rnorm = function(n, sd) 100 + stats::runif(1))
  said <- says(run_plans(fake_project(), mode = "dry", replace = replace))
  expect_true(all(summarise_plan(tried_plan(said))$value > 100))
})

test_that("a smoke test says what the first round will cost", {
  plan <- "arg_n,target_type,first,batch,target\n1,mcse,9000,500,0.1\n2,count,,9000,99999"
  plan <- fake_project(plan, with_number("Sys.sleep(0.05)"))
  said <- says(run_plans(
    plan,
    mode = "smoke",
    datasets = 2,
    cores_per_worker = 4
  ))
  # 2 x 9000 datasets of 0.05 seconds, on 4 cores: 1 core hour. The clock of
  # Windows goes in steps of about 0.015 seconds, so it can be a third less
  hours <- as.numeric(sub(
    ".*first round will take about ([0-9.]+) core hours.*",
    "\\1",
    said
  ))
  expect_gte(hours, 0.6)
  expect_lt(hours, 2.5)
})

test_that("a plan that is a data frame is tried without writing it in the project", {
  file <- fake_project()
  plan <- utils::read.csv(file)
  unlink(file)
  study <- file.path(project_of(file), "studies", "fake.R")
  expect_identical(quiet_smoke(plan, study = study)$status, c("done", "done"))
  expect_false(file.exists(file))
  expect_error(quiet_smoke(plan), "with its R file")
})

test_that("every task gets the datasets asked for, whatever its target", {
  plan <- "arg_n,target_type,first,batch,target\n1,mcse,1000,500,0.001\n2,count,,300,900"
  code <- sub(
    "aggregate(value ~ n, results, mean)",
    "table(results$task)",
    fake_code,
    fixed = TRUE
  )
  expect_equal(
    quiet_smoke(fake_project(plan, code), datasets = 3)$asked_for,
    c(3, 3)
  )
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
    code = sub(
      "sd(results$value) / sqrt(nrow(results))",
      "NA",
      fake_code,
      fixed = TRUE
    ),
    name = "precision"
  )
  said <- says(run_plans(
    fails,
    tables,
    arguments,
    precision,
    good,
    mode = "smoke"
  ))
  expect_match(said, "fails: number_n1: no fit")
  expect_match(said, "tables: summarise_study(): no table", fixed = TRUE)
  expect_match(
    said,
    "arguments: number_m1: neither function has an argument `m`"
  )
  expect_match(said, "precision: number_n1: .*no usable precision")
  expect_match(said, "good: fine")
  expect_error(quiet_smoke(good, fails, tables), "problem in fails and tables")
})

test_that("a dataset that is not the same again is a problem", {
  code <- sub(
    "rnorm(1, sd = n)",
    "as.numeric(Sys.time()) %% 1000 * 1000",
    fake_code,
    fixed = TRUE
  )
  expect_match(
    says(run_plans(fake_project(code = code), mode = "smoke")),
    "does not give the same results"
  )
})

test_that("it works with a worker", {
  skip_on_cran()
  progress <- quiet_dry(
    fake_project(),
    replace = list(draw = random),
    workers = 1
  )
  expect_identical(progress$status, c("done", "done"))
})

test_that("it checks its arguments", {
  plan <- fake_project()
  expect_error(run_plans(mode = "smoke"), "at least one plan")
  expect_error(run_plans(plan, mode = "smoke", datasets = 1), "2 or more")
  expect_error(run_plans(plan, plan, mode = "smoke"), "same name")
  expect_error(run_plans(plan, mode = "dry"), "needs stand-ins")
  expect_error(
    quiet_dry(plan, replace = list(function(n) 1)),
    "each with the name"
  )
  expect_error(quiet_dry(plan, replace = list(draw = 1)), "each with the name")
  expect_message(
    run_plans(plan, mode = "dry", replace = list(no_such = random)),
    "Not used.*no_such"
  )
})

test_that("a dry run and a smoke test warn about them, and are no error", {
  table <- "summarise_study <- function(results) data.frame(n = 1:2, bias = c(0.1, 0 / 0))"
  plan <- fake_project(code = paste0(fake_code, table))
  good <- fake_project(name = "good")
  expect_warning(
    said <- says(progress <- run_plans(good, plan, mode = "smoke")),
    "fake: the table has NaN in `bias` [(]1 of 2 rows[)]"
  )
  expect_identical(progress$status, rep("done", 4))
  expect_match(said, "good: fine.*fake: no errors, but see the warning")
  expect_warning(
    quiet_dry(plan, replace = list(draw = random)),
    "from a stand-in"
  )
  expect_no_warning(quiet_smoke(good))
})

test_that("a mode says which plan runs, how far, and which checks there are", {
  picked <- function(
    mode,
    plans = list(fake_project(name = "a"), fake_project(name = "b"))
  ) {
    pick_mode(list(mode = mode, plans = plans, max_failed = 5))
  }
  full <- picked("full")
  expect_length(full$runs, 1)
  expect_length(full$runs[[1]], 2)
  expect_null(full$checks)
  expect_true(picked("estimate")$only_first_round)
  smoke <- picked("smoke")
  expect_length(smoke$runs, 2)
  expect_equal(smoke$max_failed, 0)
  expect_true("cost_known" %in% smoke$checks)
  expect_false("cost_known" %in% picked("dry")$checks)
  expect_true(all(unlist(lapply(modes, `[[`, "checks")) %in% names(criteria)))
})
