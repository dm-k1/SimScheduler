test_that("a plan and its functions can be read, to test them", {
  study <- read_study(fake_project(), seed = 3)
  expect_named(study$conditions, study$plan$task)
  expect_identical(study$conditions$number_n2, list(generate = "number", n = 2))
  expect_type(study$functions$number(study$conditions$number_n2, 1), "double")
  expect_identical(study$functions$master_seed, 3L)
})
