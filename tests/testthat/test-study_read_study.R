test_that("a study's tasks and functions can be read, to test them", {
  study <- read_study(local_study(), seed = 3)
  expect_named(study$arguments, study$tasks$setting)
  expect_identical(study$arguments$number_n2, list(n = 2))
  expect_named(
    study$tasks,
    c("setting", "n", "target", "first_datasets", "batch")
  )
  expect_type(study$functions$number(n = 2), "double")
  expect_identical(study$functions$master_seed, 3L)
})
