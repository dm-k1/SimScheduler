test_that("a plan and its functions can be read, to test them", {
  study <- read_study(fake_project(), seed = 3)
  expect_named(study$arguments, study$plan$task)
  expect_identical(study$arguments$number_n2, list(n = 2))
  expect_type(study$functions$number(n = 2)$data, "double")
  expect_identical(study$functions$master_seed, 3L)
})
