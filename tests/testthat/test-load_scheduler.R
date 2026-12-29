test_that("a run leaves the settings of the session as they were", {
  names <- c("OMP_NUM_THREADS", "VECLIB_MAXIMUM_THREADS")
  withr::local_envvar(OMP_NUM_THREADS = "3", VECLIB_MAXIMUM_THREADS = NA)
  code <- "
    number <- function(n) Sys.getenv(c('OMP_NUM_THREADS', 'VECLIB_MAXIMUM_THREADS'))
    as_it_is <- function(data) list(measured = data.frame(omp = data[1], veclib = data[2]))
  "
  plan <- fake_project("arg_n,target_type,target,batch\n1,count,1,1", code)
  quiet_run(plan, workers = 1)
  expect_equal(
    unlist(read_results(plan)[c("omp", "veclib")], use.names = FALSE),
    c("3", "1")
  )
  expect_identical(Sys.getenv(names, NA, names = FALSE), c("3", NA))
})
