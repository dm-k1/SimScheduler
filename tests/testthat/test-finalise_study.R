test_that("only a study of which every task is done gets its results, also in an estimate", {
  # the first round is enough for one, and not for the other
  done <- local_study(
    "n = 1",
    "precision_measure = measure_own(100), first_datasets = 10, batch = 5",
    name = "done"
  )
  more <- local_study(
    "n = 1",
    "precision_measure = measure_own(0.01), first_datasets = 10, batch = 5",
    name = "more"
  )
  progress <- suppressMessages(
    run_simulations(done, more, mode = "estimate", workers = 0, budget = 1)
  )
  expect_identical(progress$status, c("done", "needs more"))
  expect_true(file.exists(file.path(
    project_of(done),
    "results",
    "tables",
    "done",
    "table.csv"
  )))
  expect_false(dir.exists(file.path(project_of(more), "results")))
})

test_that("a run says how many datasets failed, and what `summarise` gets of them", {
  code <- paste(
    failing("dataset %in% c(2, 7)"),
    "summarise_study <- function(results) {
      data.frame(rows = nrow(results), mean = mean(results$value))
    }"
  )
  stopping <- "precision_measure = measure_count(6), batch = 3"
  told <- function(...) {
    study <- local_study("n = 1", paste0(stopping, ...), code)
    said <- testthat::capture_messages(
      run_simulations(study, workers = 0, budget = 1)
    )
    list(said = paste(said, collapse = ""), table = summarise_results(study))
  }
  with <- told()
  expect_match(with$said, "fake: 2 datasets failed. In the results they are")
  expect_match(with$said, "`summarise` gets them too")
  expect_equal(with$table, data.frame(rows = 8, mean = NA_real_))
  without <- told(", drop_failed = TRUE")
  expect_match(without$said, "`summarise` does not get them")
  expect_equal(without$table$rows, 6)
  expect_false(is.na(without$table$mean))

  # nothing failed, nothing is said
  expect_no_message(quiet_run(local_study()), message = "failed")
})

test_that("a dataset that failed with one method is dropped for all", {
  code <- sub(
    "mean(x),",
    "if (x[1] > 0.5) stop('no fit') else mean(x),",
    compare_code,
    fixed = TRUE
  )
  code <- sub(
    "aggregate(value ~ method, results, mean)",
    "results",
    code,
    fixed = TRUE
  )
  study <- local_compare(
    code,
    stopping = "precision_measure = measure_count(12), batch = 4, drop_failed = TRUE"
  )
  quiet_run(study, max_failed_datasets = 50)
  got <- summarise_results(study)
  expect_identical(got, read_results(study, drop_failed = TRUE))
  expect_equal(as.vector(table(got$method)), c(12, 12))
  expect_false("error" %in% names(got))
  expect_gt(nrow(read_results(study)), 24)
})
