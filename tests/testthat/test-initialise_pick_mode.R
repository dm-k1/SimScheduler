quiet_smoke <- function(...) {
  suppressMessages(run_simulations(..., mode = "smoke"))
}
quiet_dry <- function(..., dry_replacements) {
  suppressMessages(run_simulations(
    ...,
    mode = "dry",
    dry_replacements = dry_replacements
  ))
}
says <- function(code) {
  paste(testthat::capture_messages(try(code, silent = TRUE)), collapse = "")
}
random <- function(n) rnorm(1)

## The study in the temporary folder, as the message names it
tried_study <- function(said) {
  sub('.*summarise_results[(]"([^"]*)".*', "\\1", said)
}

test_that("a study without problems is fine, and nothing in the project changes", {
  study <- local_study()
  before <- list.files(project_of(study), recursive = TRUE)
  said <- says(progress <- run_simulations(study, mode = "smoke"))
  expect_identical(progress$status, c("done", "done"))
  expect_equal(progress$asked_for, c(3, 3))
  expect_identical(list.files(project_of(study), recursive = TRUE), before)
  # in a batch of two and one of one
  batches <- saved_batches(tried_study(said))
  sizes <- vapply(batches, function(batch) nrow(batch$datasets), 1L)
  expect_identical(unname(sizes), c(2L, 1L, 2L, 1L))
  # its tables can be looked at afterwards
  expect_match(said, "fake: fine")
  expect_equal(summarise_results(tried_study(said))$n, 1:2)
})

test_that("the stand-ins take the place of a study's functions, and of a package's", {
  slow <- sub("rnorm(1, sd = n)", "stop('too slow')", fake_code, fixed = TRUE)
  study <- local_study(code = slow)
  expect_error(quiet_smoke(study), "problem in fake")
  expect_identical(
    quiet_dry(study, dry_replacements = list(draw = random))$status,
    c("done", "done")
  )

  replace <- list(rnorm = function(n, sd) 100 + stats::runif(1))
  said <- says(run_simulations(
    local_study(),
    mode = "dry",
    dry_replacements = replace
  ))
  expect_true(all(summarise_results(tried_study(said))$value > 100))
})

test_that("a stand-in can take the place of a function that simulation() names", {
  study <- local_study()
  constant <- function(n) if (n == 2) 7 else rnorm(1)
  said <- says(run_simulations(
    study,
    mode = "dry",
    dry_replacements = list(number = constant)
  ))
  expect_equal(summarise_results(tried_study(said))$value[2], 7)
})

test_that("the first setting of each task is tried, and a full run has all", {
  study <- local_study(
    "tasks = list(create_task(n = c(3, 1)), create_task(n = c(2, 4)))",
    "precision_measure = measure_count(4)"
  )
  for (mode in c("smoke", "dry")) {
    said <- says(progress <- run_simulations(study, mode = mode))
    expect_identical(progress$setting, c("number_n3", "number_n2"))
    expect_equal(progress$asked_for, c(3, 3))
    expect_no_match(said, "first round")
  }
  expect_length(quiet_run(study)$setting, 4)
})

test_that("every task gets the datasets asked for, whatever its stopping rule", {
  code <- sub(
    "aggregate(value ~ n, results, mean)",
    "table(results$setting)",
    fake_code,
    fixed = TRUE
  )
  for (own in c(
    ".precision_measure = measure_own(0.001), .first_datasets = 1000",
    ".precision_measure = measure_count(900)"
  )) {
    tasks <- paste0(
      "tasks = list(create_task(n = 1, ",
      own,
      "), create_task(n = 1000))"
    )
    stopping <- "precision_measure = measure_count(2), batch = 300"
    asked <- quiet_smoke(local_study(tasks, stopping, code))
    expect_equal(asked$asked_for, c(3, 3))
  }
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
    "m = 1",
    "precision_measure = measure_own(1), first_datasets = 10, batch = 5",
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
  said <- says(run_simulations(
    fails,
    tables,
    arguments,
    precision,
    good,
    mode = "smoke"
  ))
  expect_match(said, "fails: number_n1: no fit")
  expect_match(said, "tables: summarise: no table", fixed = TRUE)
  expect_match(
    said,
    "arguments: The study arguments cannot be read.*has no argument `m`"
  )
  expect_match(said, "precision: number_n1: .*no usable precision")
  expect_match(said, "good: fine")
  expect_error(quiet_smoke(good, fails, tables), "problem in fails and tables")
})

test_that("a problem is shown as it is, also with braces", {
  study <- local_study(code = with_number("stop('no {n}\\nsecond line')"))
  said <- says(run_simulations(study, mode = "smoke"))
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
    says(run_simulations(local_study(code = code), mode = "smoke")),
    "does not give the same results"
  )
})

test_that("it works with a worker", {
  skip_on_cran()
  progress <- quiet_dry(
    local_study(),
    dry_replacements = list(draw = random),
    workers = 1
  )
  expect_identical(progress$status, c("done", "done"))
})

test_that("a dry run and a smoke test warn about them, and are no error", {
  table <- "summarise_study <- function(results) data.frame(n = 1:2, bias = c(0.1, 0 / 0))"
  study <- local_study(code = paste0(fake_code, table))
  good <- local_study(name = "good")
  expect_warning(
    said <- says(progress <- run_simulations(good, study, mode = "smoke")),
    "fake: the table has NaN in `bias` [(]1 of 2 rows[)]"
  )
  expect_identical(progress$status, rep("done", 4))
  expect_match(said, "good: fine.*fake: no errors, but see the warning")
  expect_warning(
    quiet_dry(study, dry_replacements = list(draw = random)),
    "from a stand-in"
  )
  expect_no_warning(quiet_smoke(good))
})

test_that("a mode says what runs, how far, and which checks there are", {
  picked <- function(
    mode,
    studies = list(local_study(name = "a"), local_study(name = "b"))
  ) {
    pick_mode(list(mode = mode, studies = studies, max_failed_datasets = 5))
  }
  full <- picked("full")
  expect_length(full$runs, 1)
  expect_length(full$runs[[1]], 2)
  expect_null(full$checks)
  expect_true(picked("estimate")$only_first_round)
  smoke <- picked("smoke")
  expect_length(smoke$runs, 2)
  expect_equal(smoke$max_failed_datasets, 0)
  expect_true("cost_known" %in% smoke$checks)
  expect_false("cost_known" %in% picked("dry")$checks)
  expect_true(all(unlist(lapply(modes, `[[`, "checks")) %in% names(criteria)))
})

test_that("a smoke test has every method, in a batch of two and a batch of one", {
  study <- local_compare(design = "n = c(5, 6)")
  said <- says(progress <- run_simulations(study, mode = "smoke"))
  expect_identical(progress$setting, rep("sample_of_n5", 2))
  expect_identical(progress$method, c("mean", "the median"))
  batches <- saved_batches(tried_study(said))
  datasets <- lapply(unname(batches), function(one) one$datasets$dataset)
  expect_equal(datasets, rep(list(1:2, 3), 2))
})
