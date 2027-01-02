test_that("one dataset can be run again, from the final table's setting and dataset", {
  study <- local_study()
  quiet_run(study, seed = 3)
  table <- read.csv(file.path(
    project_of(study),
    "results",
    "per_dataset",
    "fake.csv"
  ))
  expect_equal(table$value, read_results(study)$value)
  expect_named(
    table,
    c("master_seed", "setting", "dataset", "n", "value", "error")
  )
  row <- table[nrow(table) - 1, ]
  one <- quiet_rerun(study, row$setting, row$dataset)
  expect_equal(one$results$value, row$value)
  expect_identical(one$data[[as.character(row$dataset)]], one$results$value)
  expect_error(
    rerun_datasets(study, "no such", 1),
    "has no setting \"no such\""
  )
})

test_that("only whole numbers and one known setting are accepted", {
  study <- as_it_is_now(local_study())
  for (wrong in list(c(1, 7.5), 0, "1", NA, numeric())) {
    expect_error(rerun_datasets(study, "number_n1", wrong), "whole numbers")
  }
  expect_error(
    rerun_datasets(study, c("number_n1", "number_n2"), 1, seed = 0),
    "one setting"
  )
  expect_error(rerun_datasets(study, "number_n1", 1, workers = 1.5), "workers")
  expect_error(
    rerun_datasets(study, "number_n1", 1, save_data = "yes"),
    "save_data"
  )
  twice <- quiet_rerun(study, "number_n1", c(3, 1, 3), seed = 0)
  expect_identical(twice$results$dataset, c(1, 3))
})

test_that("an argument whose name begins with method is not the method", {
  lines <- c(
    "number <- function(method_used) 1",
    "as_it_is <- function(data, method_used) {",
    "  list(measured = data.frame(value = nchar(method_used)))",
    "}"
  )
  value <- function(argument) {
    code <- gsub("method_used", argument, lines)
    study <- local_study(
      paste0(argument, " = 'xyz'"),
      "precision_measure = measure_count(1), batch = 1",
      code,
      analyse = paste0(
        "create_analysis(as_it_is, .from_generate = '",
        argument,
        "')"
      )
    )
    quiet_rerun(as_it_is_now(study), "number_xyz", 1, seed = 0)$results$value
  }
  expect_equal(c(value("method_used"), value("used")), c(3, 3))

  # a number, in a run in which something is still to come back
  code <- "
    number <- function(method_n) rnorm(1)
    as_it_is <- function(data) list(measured = data.frame(value = data))"
  study <- local_study(
    "method_n = 5",
    "precision_measure = measure_mcse(100), first_datasets = 4, batch = 2",
    code
  )
  expect_identical(quiet_run(study)$status, "done")
})

test_that("the datasets of a batch give the same again, and nothing is saved", {
  study <- local_study()
  quiet_run(study)
  batch <- read_batch(study, "number_n2", 2)
  expect_equal(batch$datasets$dataset, 6:10)
  before <- snapshot(study)
  files <- list.files(project_of(study), recursive = TRUE)
  for (workers in c(0, 2)) {
    again <- quiet_rerun(
      study,
      "number_n2",
      c(6:10, 999),
      workers = workers
    )
    expect_identical(again$results$value[1:5], batch$results$value)
    expect_identical(again$datasets$seed[1:5], batch$datasets$seed)
    expect_identical(
      again$compared,
      data.frame(
        dataset = c(6:10, 999),
        compared = c(rep("the same", 5), "not saved")
      )
    )
    expect_length(again$errors, 0)
  }
  expect_named(again$results, names(suppressWarnings(read_results(study))))
  expect_identical(snapshot(study), before)
  expect_identical(list.files(project_of(study), recursive = TRUE), files)
})

test_that("it needs a seed when nothing is saved, and otherwise uses that of the batches", {
  study <- as_it_is_now(local_study())
  again <- function(...) quiet_rerun(study, "number_n1", 1:3, ...)
  expect_error(again(), "nothing is saved of fake.*`seed`")
  expect_error(again(seed = 1.5), "`seed` must be one whole number")
  before <- again(seed = 3)
  expect_identical(before$compared$compared, rep("not saved", 3))
  quiet_run(study, seed = 3)
  expect_identical(again()$data, before$data)
  expect_identical(again()$compared$compared, rep("the same", 3))
  expect_identical(again(seed = 3)$data, before$data)
  expect_error(again(seed = 4), "has batches with master seed 3, not 4")
})

test_that("the CSV file and the R file are enough, from any folder", {
  study <- planned_study()
  quiet_run(study, seed = 3)
  saved <- read_batch(study, "number_n2", 1)
  apart <- withr::local_tempdir()
  file.copy(c(its_plan(study), code_file(study)), apart)
  withr::local_dir(withr::local_tempdir())
  csv <- file.path(apart, "fake.csv")
  expect_error(rerun_datasets(csv, "number_n2", 2), "nothing is saved")
  again <- quiet_rerun(csv, "number_n2", 2:4, seed = 3)
  expect_identical(again$results$value, saved$results$value[2:4])
  expect_length(list.files(), 0)
})

test_that("changed code is a warning, and you see what it changes", {
  study <- local_study()
  quiet_run(study)
  before <- snapshot(study)
  change_study(study, "rnorm(1, sd = n)", "10 + rnorm(1, sd = n)")
  expect_warning(
    again <- quiet_rerun(study, "number_n1", 1:2),
    "fake/number_n1: draw"
  )
  expect_match(again$compared$compared, "^`value` was .* and is now ")
  expect_identical(snapshot(study), before)
})

test_that("a failing dataset gives its real error, and the others go on", {
  code <- sub(
    "as_it_is <- function(data) ",
    "as_it_is <- function(data, dataset) {
      if (dataset == 2) too_hard(data)
      if (dataset == 3) rlang::abort('no fit', class = 'my_error')
      list(measured = data.frame(value = data))
    }
    too_hard <- function(data) stop('it is {too} hard')
    unused <- function(data) ",
    fake_code,
    fixed = TRUE
  )
  study <- local_study(
    "n = 1",
    "precision_measure = measure_count(3), batch = 3",
    code
  )
  quiet_run(study, max_failed_datasets = 10)
  for (workers in 0:1) {
    expect_warning(
      again <- quiet_rerun(study, "number_n1", 1:3, workers = workers),
      "2 of these failed.*it is \\{too\\} hard"
    )
    expect_named(again$errors, c("2", "3"))
    first <- again$errors[["2"]]
    expect_identical(conditionMessage(first), "it is {too} hard")
    expect_match(deparse(conditionCall(first)), "too_hard(data)", fixed = TRUE)
    expect_match(
      paste(format(first$trace), collapse = " "),
      "too_hard(data)",
      fixed = TRUE
    )
    expect_s3_class(again$errors[["3"]], "my_error")
    # also the data on which the analysis failed
    expect_named(again$data, c("1", "2", "3"))
    expect_identical(is.na(again$results$error), c(TRUE, FALSE, FALSE))
    # it failed in the run too
    expect_identical(again$compared$compared, rep("the same", 3))
  }
})

test_that("with methods, an error says of which one it is", {
  code <- sub(
    "median(x) + rnorm(1, sd = 0.01)",
    "stop('no fit')",
    compare_code,
    fixed = TRUE
  )
  again <- suppressWarnings(quiet_rerun(
    as_it_is_now(local_compare(code)),
    "sample_of_n5",
    4,
    seed = 0
  ))
  expect_named(again$errors, "the median/4")
  expect_identical(again$results$error, c(NA, "no fit"))
  expect_named(again$data, "4")
})

test_that("how a dataset compares is said in words", {
  batch <- function(error = NA_character_, value = 1, time = 1) {
    list(
      results = data.frame(value = value, time = time, dataset = 1)[
        is.na(error),
      ],
      measured = "value",
      datasets = data.frame(dataset = 1, error = error)
    )
  }
  compare <- function(saved, now) compare_dataset(list(saved), list(now), 1)
  expect_identical(compare(batch(), batch()), "the same")
  expect_match(compare(batch(), batch(value = 2)), "`value` was 1 and is now 2")
  expect_match(
    compare(batch(), batch(time = 2)),
    "the same, but not in `other`: time"
  )
  expect_match(compare(batch(), batch("no fit\nx")), "it fails now: no fit$")
  expect_match(compare(batch("no fit\nx"), batch()), "failed before: no fit$")
  expect_match(compare(batch("a"), batch("b")), "another error: a$")
  expect_identical(compare(batch("a"), batch("a")), "the same")
  # it failed first, and succeeded when it was tried again
  both <- list(batch("a"), batch())
  expect_identical(compare_dataset(both, list(batch()), 1), "the same")
})

test_that("a worker that stops is a failure of its datasets", {
  study <- local_study(
    code = with_number("if (dataset == 2) quit('no')")
  )
  as_it_is_now(study)
  expect_warning(
    again <- quiet_rerun(study, "number_n1", 2, seed = 0, workers = 1),
    "1 of these failed"
  )
  expect_named(again$errors, "2")
  expect_false(is.na(again$results$error))
})

test_that("results and data are saved when asked, in a folder of their own", {
  study <- local_study()
  quiet_run(study)
  before <- snapshot(study)
  again <- quiet_rerun(
    study,
    "number_n1",
    1:2,
    save_results = TRUE,
    save_data = TRUE
  )
  quiet_rerun(study, "number_n1", 1, save_data = TRUE)
  reruns <- file.path(project_of(study), "reruns", "fake")
  folders <- list.files(reruns, full.names = TRUE)
  expect_length(folders, 2)
  expect_setequal(list.files(folders[1]), c("results.csv", "data.rds"))
  expect_identical(list.files(folders[2]), "data.rds")
  results <- read.csv(file.path(folders[1], "results.csv"))
  expect_equal(results$value, again$results$value)
  saved <- readRDS(file.path(folders[1], "data.rds"))
  expect_identical(saved$setting, "number_n1")
  expect_identical(saved$data, again$data)
  expect_identical(snapshot(study), before)
})

test_that("a batch that is not there is an error", {
  study <- local_study()
  quiet_run(study)
  expect_error(
    read_batch(study, "number_n1", 99),
    "no batch 99. There are: 1, 2"
  )
})
