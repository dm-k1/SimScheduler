test_that("a simulation with a mistake is refused, and says which argument", {
  number <- function(n) 1
  same <- function(data) NULL
  refused <- function(why, ..., analyse = same) {
    expect_error(
      simulation(
        ...,
        generate = number,
        analyse = analyse,
        tasks = create_task(n = 1),
        precision_measure = measure_count(1)
      ),
      why
    )
  }
  refused("`analyse` must be a function", analyse = "same")
  refused("`analyse` is missing", analyse = NULL)
  refused("`summarise` must be a function", summarise = "table")
  refused("`methods` must be a list", methods = same)
  refused("unused argument", size = 1)
  refused("`drop_failed` must be TRUE or FALSE", drop_failed = NA)
  with_generate <- function(why, ...) {
    expect_error(
      simulation(..., analyse = same, precision_measure = measure_count(1)),
      why
    )
  }
  with_generate("a function with a name", generate = function(n) 1)
  with_generate("must be a function, and not its name", generate = "number")
  with_generate("`generate` is missing", tasks = create_task(n = 1))
})

test_that("two functions for the analysis are not mixed up", {
  number <- function(n) 1
  analyse <- function(data) NULL
  expect_error(
    simulation(
      tasks = list(create_task(n = 1), create_task(n = 2, .analyse = analyse)),
      generate = number,
      analyse = function(data) 5,
      precision_measure = measure_count(1)
    ),
    "Two functions for `analyse`"
  )
})

test_that("a simulation shows what it would run", {
  sample_of <- function(n) stats::rnorm(n)
  centre <- function(data, method) NULL
  methods <- list(mean = mean, median = stats::median)
  expect_snapshot({
    simulation(
      generate = sample_of,
      tasks = create_task(n = 1:2),
      analyse = centre,
      precision_measure = measure_count(500),
      methods = methods
    )
    simulation(
      generate = sample_of,
      tasks = create_task(n = 1),
      analyse = function(data) NULL,
      precision_measure = measure_mcse(0.1),
      first_datasets = 10
    )
  })
})

test_that("a number that is almost whole is refused, and says what to do", {
  made <- function(...) {
    simulation(
      tasks = create_task(...),
      generate = rnorm,
      analyse = function(data) data,
      precision_measure = measure_count(5)
    )
  }
  expect_error(made(n = 0.29 * 100), "28.999999999999996, which is almost 29")
  expect_error(made(n = c(5, 0.29 * 100)), "put `round\\(\\)` around it")
  expect_error(made(n = 5, .label_size = 0.29 * 100), "`label_size`")
  # these are what they should be
  for (n in list(29, 29L, round(0.29 * 100), 0.5, 1.0001, 1e15 + 0.5)) {
    expect_s3_class(made(n = c(n, 3)), "simulation")
  }
  expect_s3_class(made(n = 5, mean = 0.1 * 3 - 0.3), "simulation") # near 0
})
