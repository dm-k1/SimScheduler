test_that("what a function returns is checked, and a mistake is saved as the error", {
  error <- function(returned) {
    fns <- list(generate = function() 1, analyse = function(data) returned)
    run_batch(fns, list(), 1, 1)$datasets$error
  }
  one <- data.frame(value = 1)
  expect_identical(error(list(measured = one)), NA_character_)
  expect_match(error(one), "list with a data frame `measured`")
  expect_match(error(list(measured = 1)), "list with a data frame `measured`")
  expect_match(error(list(measured = one, extra = 1)), "not extra")
  expect_match(error(list(measured = one, other = data.frame(a = 1:2))), "as many rows")
  expect_match(error(list(measured = one, other = one)), "same name")
  expect_match(error(list(measured = data.frame(dataset = 1))), "SimScheduler adds these")
})

test_that("a dataset does not depend on its batch, and gets its number if it asks", {
  fns <- list(
    generate = function(n) rnorm(n),
    analyse = function(data, dataset) list(measured = data.frame(value = data, number = dataset))
  )
  seeds <- dataset_seeds(0, "study", "task", 1:4)
  whole <- run_batch(fns, list(n = 1), 1:4, seeds)
  part <- run_batch(fns, list(n = 1), 3:4, seeds[3:4])
  expect_equal(whole$results$number, 1:4)
  expect_equal(part$results$value, whole$results$value[3:4])
  expect_identical(whole$measured, c("value", "number"))
})

test_that("data that are R code are passed on, not run", {
  code <- "
    number <- function(n) quote(x + y)
    as_it_is <- function(data) list(measured = data.frame(names = length(all.vars(data))))
  "
  plan <- fake_project("arg_n,target_type,target,batch\n1,count,1,1", code)
  quiet_run(plan)
  expect_equal(read_results(plan)$names, 2)
})

test_that("warnings are saved per dataset and counted, and the results stay the same", {
  noisy <- with_number(
    "if (dataset == 2) { for (i in 1:2) warning('did not converge'); warning('check it') }"
  )
  plan <- fake_project("arg_n,target_type,target,batch\n1,count,3,3", noisy)
  expect_no_warning(
    expect_message(
      progress <- run_plans(plan, workers = 0, budget = 1),
      "3 datasets; 1 with a warning, the first: did not converge\n"
    ) |>
      suppressMessages()
  )
  expect_equal(progress$warned, 1)
  datasets <- read_batch(plan, "number_n1", 1)$datasets
  expect_identical(datasets$warning, c(NA, "did not converge\ncheck it", NA))
  expect_identical(datasets$error, rep(NA_character_, 3))
  expect_warning(one <- run_one(plan, "number_n1", 2), "check it") |> suppressWarnings()
  expect_identical(read_results(plan)$value[2], one$results$value)
})
