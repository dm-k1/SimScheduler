test_that("hours and seconds are given in words", {
  expect_identical(hours_in_words(0.01, "about "), "less than 0.1")
  expect_identical(hours_in_words(2.04, "about "), "about 2.0")
  expect_identical(
    time_in_words(40, workers = 5, cores_per_worker = 4),
    "2.0 hours on 5 workers"
  )
  expect_identical(
    time_in_words(3, workers = 0, cores_per_worker = 1),
    "3.0 hours on 1 worker"
  )
  expect_identical(seconds_in_words(0.2), "less than a second")
  expect_identical(seconds_in_words(40), "about 40 seconds")
  expect_identical(seconds_in_words(600), "about 10 minutes")
  expect_identical(seconds_in_words(9000), "about 2.5 hours")
})

test_that("a clock has hours, minutes and seconds", {
  expect_identical(as_clock(3723.4), "1:02:03")
  expect_identical(as_clock(59.6), "0:01:00")
  expect_identical(as_clock(-3), "0:00:00")
  expect_identical(as_clock(100 * 3600), "100:00:00")
})
