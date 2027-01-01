test_that("what a function returns is checked, and a mistake is saved as the error", {
  error <- function(returned) {
    fns <- list(generate = function() 1, analyse = function(data) returned)
    run_batch(fns, list(), 1, 1, 1, taken = c("dataset", "n"))$datasets$error
  }
  one <- data.frame(value = 1)
  expect_identical(error(list(measured = one)), NA_character_)
  expect_match(error(one), "list with a data frame `measured`")
  expect_match(error(list(measured = 1)), "list with a data frame `measured`")
  expect_match(error(list(measured = one, extra = 1)), "not `extra`")
  expect_match(
    error(list(measured = one, other = data.frame(a = 1:2))),
    "as many rows"
  )
  expect_match(error(list(measured = one, other = one)), "same name")
  expect_match(
    error(list(measured = one, other = data.frame(n = 1))),
    "a column `n`, .* another name"
  )
})

test_that("an error and a warning are saved as text that is the same on every computer", {
  long <- strrep("a long line ", 20)
  fns <- list(
    generate = function() 1,
    analyse = function(data) {
      cli::cli_warn("{.val {long}}")
      cli::cli_abort(c("{.val {long}}", i = "with {.code {'{braces}'}}"))
    }
  )
  # as in a narrow console with colours
  withr::local_options(
    cli.num_colors = 256L,
    cli.width = 40,
    cli.condition_width = 40
  )
  saved <- run_batch(fns, list(), 1, 1, 1, "dataset")$datasets
  expect_identical(
    saved$error,
    paste0('"', long, '"\ni with `{braces}`')
  )
  expect_identical(saved$warning, paste0('"', long, '"'))
})

test_that("a dataset does not depend on its batch, and gets its number if it asks", {
  fns <- list(
    generate = function(n) rnorm(n),
    analyse = function(data, dataset) {
      list(measured = data.frame(value = data, number = dataset))
    }
  )
  seeds <- 1:4
  whole <- run_batch(fns, list(n = 1), 1:4, seeds, seeds, "dataset")
  part <- run_batch(fns, list(n = 1), 3:4, seeds[3:4], seeds[3:4], "dataset")
  expect_equal(whole$results$number, 1:4)
  expect_equal(part$results$value, whole$results$value[3:4])
  expect_identical(whole$measured, c("value", "number"))
})

test_that("data that are R code are passed on, not run", {
  code <- "
    number <- function(n) quote(x + y)
    as_it_is <- function(data) list(measured = data.frame(names = length(all.vars(data))))
  "
  study <- local_study(
    "n = 1",
    "precision_measure = measure_count(1), batch = 1",
    code
  )
  quiet_run(study)
  expect_equal(read_results(study)$names, 2)
})

test_that("warnings are saved per dataset and counted, and the results stay the same", {
  noisy <- with_number(
    "if (dataset == 2) { for (i in 1:2) warning('did not converge'); warning('check it') }"
  )
  study <- local_study(
    "n = 1",
    "precision_measure = measure_count(3), batch = 3",
    noisy
  )
  expect_no_warning(
    expect_message(
      progress <- run_simulations(study, workers = 0, budget = 1),
      "3 datasets; 1 with a warning, the first: did not converge$"
    ) |>
      suppressMessages()
  )
  expect_equal(progress$warned, 1)
  datasets <- read_batch(study, "number_n1", 1)$datasets
  expect_identical(datasets$warning, c(NA, "did not converge\ncheck it", NA))
  expect_identical(datasets$error, rep(NA_character_, 3))
  expect_warning(one <- quiet_rerun(study, "number_n1", 2), "check it")
  expect_identical(read_results(study)$value[2], one$results$value)
})

test_that("the data and the analysis each start from the seed that they are given", {
  local_mocked_bindings(seeds_from = function(...) {
    stop("a worker makes no seeds")
  })
  fns <- list(
    generate = function() rnorm(1),
    analyse = function(data) {
      list(measured = data.frame(data, analysis = rnorm(1)))
    }
  )
  batch <- run_batch(fns, list(), 1:2, c(5, 5), c(6, 7), "dataset")
  expect_identical(batch$datasets$error, rep(NA_character_, 2))
  expect_equal(batch$results$data, rep(from_seed(5, rnorm(1)), 2))
  expect_equal(
    batch$results$analysis,
    c(from_seed(6, rnorm(1)), from_seed(7, rnorm(1)))
  )
})
