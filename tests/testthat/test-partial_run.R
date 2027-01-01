## A run with two tasks, of which one already has datasets
part_of <- function(study, asked, ...) {
  opened <- open_study(study)
  settings <- list(workers = 0, max_minutes = Inf, cores_per_worker = 1)
  partial_new(opened$tasks, asked, opened$seed, settings, ...)
}

test_that("it runs what was asked once, also what is saved, with the same seeds", {
  study <- local_study()
  quiet_run(study)
  before <- snapshot(study)
  asked <- list(`fake/number_n1` = c(2, 90), `fake/number_n2` = 1:12)
  again <- partial_run(part_of(study, asked))
  expect_named(again, names(asked))
  expect_length(again[[2]], 3) # batches of 5
  datasets <- lapply(again, function(batches) {
    dplyr::bind_rows(lapply(batches, `[[`, "datasets"))
  })
  expect_equal(datasets[[1]]$dataset, c(2, 90))
  expect_equal(sort(datasets[[2]]$dataset), 1:12)
  batch <- read_batch(study, "number_n2", 1)
  expect_identical(again[[2]][[1]]$results, batch$results)
  expect_identical(datasets[[2]]$seed[1:5], batch$datasets$seed)
  expect_identical(snapshot(study), before)
})

test_that("only in full does it give the data and the errors", {
  study <- local_study(code = failing("dataset == 2"))
  asked <- list(`fake/number_n1` = 1:3)
  plain <- partial_run(part_of(study, asked))[[1]][[1]]
  expect_named(plain, c("results", "measured", "datasets"))
  full <- partial_run(part_of(study, asked, full = TRUE))[[1]][[1]]
  # no data: it failed while they were made
  expect_named(full$data, c("1", "3"))
  expect_named(full$errors, "2")
  same <- c("results", "measured")
  expect_identical(full[same], plain[same])
})
