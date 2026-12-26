test_that("workers give the same results as this process", {
  here <- fake_project()
  quiet_run(here)
  plan <- fake_project()
  progress <- quiet_run(plan, workers = 3)
  expect_identical(progress$status, c("done", "done"))
  expect_identical(read_results(plan), read_results(here))
  expect_identical(saved_files(plan), saved_files(here))
})

test_that("a batch whose worker crashed is run again; one that keeps crashing is set aside", {
  flag <- tempfile()
  code <- with_number(sprintf(
    "once <- n == 1 && dataset == 3 && file.create('%s.new') && file.link('%s.new', '%s')
     if (once || n == 2 && dataset == 1) tools::pskill(Sys.getpid(), 9)",
    flag,
    flag,
    flag
  ))
  plan <- fake_project(
    "arg_n,target_type,target,batch\n1,count,6,2\n2,count,4,2\n3,count,4,2",
    code
  )
  progress <- suppressWarnings(quiet_run(plan, workers = 2, max_lost = 2))
  expect_identical(progress$status[c(1, 3)], c("done", "done"))
  expect_match(progress$status[2], "set aside: a batch was lost 2 times")
  expect_true(file.exists(flag))
  results <- read_results(plan) |> suppressWarnings()
  expect_equal(results$dataset[results$n == 1], 1:6)
})
