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
  plan <- local_study()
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
  plan <- local_study(code = slow)
  expect_error(quiet_smoke(plan), "problem in fake")
  expect_identical(
    quiet_dry(plan, replace = list(draw = random))$status,
    c("done", "done")
  )

  replace <- list(rnorm = function(n, sd) 100 + stats::runif(1))
  said <- says(run_plans(local_study(), mode = "dry", replace = replace))
  expect_true(all(summarise_plan(tried_plan(said))$value > 100))
})

test_that("a plan that is a data frame is tried without writing it in the project", {
  file <- local_study()
  plan <- utils::read.csv(file)
  unlink(file)
  study <- file.path(project_of(file), "studies", "fake.R")
  expect_identical(quiet_smoke(plan, study = study)$status, c("done", "done"))
  expect_false(file.exists(file))
  expect_error(quiet_smoke(plan), "with its R file")
})

test_that("the R file that is given is the one that runs, or it is an error", {
  file <- local_study()
  project <- project_of(file)
  before <- readLines(file)
  plan <- create_plan("number", "as_it_is", arg_n = 9, target = 1)
  # another study with the same name, next to the folder studies/
  dir.create(file.path(project, "mine"))
  mine <- file.path(project, "mine", "fake.R")
  writeLines(sub("rnorm(1, sd = n)", "100", fake_code, fixed = TRUE), mine)
  for (mode in c("full", "smoke")) {
    expect_error(
      suppressMessages(
        run_plans(plan, study = mine, mode = mode, workers = 0, budget = 1)
      ),
      "must be in a folder .*studies"
    )
  }
  expect_error(quiet_smoke(plan, study = file), "must be in a folder")
  text <- file.path(project, "studies", "fake.txt")
  file.copy(mine, text)
  expect_error(quiet_smoke(plan, study = text), "must be in a folder")
  expect_identical(readLines(file), before)

  # from inside that folder, where the path does not name it
  withr::local_dir(file.path(project, "studies"))
  quiet_run(plan, study = "fake.R")
  expect_equal(read_plan(file)$arg_n, 9)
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
    quiet_smoke(local_study(plan, code), datasets = 3)$asked_for,
    c(3, 3)
  )
})

test_that("it says what is wrong, and tries the other studies too", {
  good <- local_study(name = "good")
  fails <- local_study(code = failing("dataset == 2"), name = "fails")
  tables <- local_study(
    code = sub(
      "aggregate(value ~ n, results, mean)",
      "stop('no table')",
      fake_code,
      fixed = TRUE
    ),
    name = "tables"
  )
  arguments <- local_study(
    "arg_m,target_type,first,batch,target\n1,mcse,10,5,1",
    name = "arguments"
  )
  precision <- local_study(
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

test_that("a problem is shown as it is, also with braces", {
  plan <- local_study(code = with_number("stop('no {n}\\nsecond line')"))
  said <- says(run_plans(plan, mode = "smoke"))
  expect_match(said, "fake: number_n1: no {n} second line", fixed = TRUE)
})

test_that("a dataset that is not the same again is a problem", {
  code <- sub(
    "rnorm(1, sd = n)",
    "as.numeric(Sys.time()) %% 1000 * 1000",
    fake_code,
    fixed = TRUE
  )
  expect_match(
    says(run_plans(local_study(code = code), mode = "smoke")),
    "does not give the same results"
  )
})

test_that("it works with a worker", {
  skip_on_cran()
  progress <- quiet_dry(
    local_study(),
    replace = list(draw = random),
    workers = 1
  )
  expect_identical(progress$status, c("done", "done"))
})

test_that("a dry run and a smoke test warn about them, and are no error", {
  table <- "summarise_study <- function(results) data.frame(n = 1:2, bias = c(0.1, 0 / 0))"
  plan <- local_study(code = paste0(fake_code, table))
  good <- local_study(name = "good")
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
    plans = list(local_study(name = "a"), local_study(name = "b"))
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
