test_that("a run leaves the settings of the session as they were", {
  names <- c("OMP_NUM_THREADS", "VECLIB_MAXIMUM_THREADS")
  withr::local_envvar(OMP_NUM_THREADS = "3", VECLIB_MAXIMUM_THREADS = NA)
  code <- "
    number <- function(n) Sys.getenv(c('OMP_NUM_THREADS', 'VECLIB_MAXIMUM_THREADS'))
    as_it_is <- function(data) list(measured = data.frame(omp = data[1], veclib = data[2]))
  "
  study <- local_study(
    "n = 1",
    "precision_measure = measure_count(1), batch = 1",
    code
  )
  quiet_run(study, workers = 1)
  expect_equal(
    unlist(read_results(study)[c("omp", "veclib")], use.names = FALSE),
    c("3", "1")
  )
  expect_identical(Sys.getenv(names, NA, names = FALSE), c("3", NA))
})
