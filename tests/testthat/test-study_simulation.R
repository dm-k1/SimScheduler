test_that("a design has a row for every combination, and the first column changes slowest", {
  design <- create_design(shape = c("normal", "skewed"), n = c(10L, 50L))
  expect_identical(
    design,
    data.frame(
      shape = rep(c("normal", "skewed"), each = 2),
      n = c(10, 50, 10, 50)
    )
  )
  expect_identical(dim(create_design()), c(1L, 0L))
  expect_error(create_design(1), "needs a name")
})

test_that("a design holds only text, numbers, TRUE and FALSE", {
  model <- stats::lm(dist ~ speed, datasets::cars)
  wrong <- list(y ~ x, model, mean, quote(a + b), list(y ~ x), Sys.Date())
  for (value in c(wrong, list(matrix(1:4, 2), data.frame(a = 1:2)))) {
    expect_error(create_design(x = value), "`x` .*only text, numbers")
  }
})

stops <- function(...) {
  number <- function(n) 1
  same <- function(data) NULL
  simulation(create_design(n = 1), number, same, ...)$stopping
}

test_that("a study stops by a rule or at a fixed number of datasets", {
  own <- function(results) NULL
  rule <- stops(stop_rule = own, target = 0.1, first_datasets = 20)
  expect_identical(
    rule[c("name", "target", "first", "batch")],
    list(
      name = "own",
      target = 0.1,
      first = 20,
      batch = 20
    )
  )
  expect_identical(rule$needed, needed_for_mcse)
  fixed <- stops(datasets_needed = 500)
  expect_null(fixed$measure)
  expect_identical(c(fixed$target, fixed$batch), c(500, 1))
  package <- stops(
    stop_rule = SimScheduler::mcse_of_means,
    target = 1,
    first_datasets = 2,
    batch = 1
  )
  expect_identical(package$name, "mcse_of_means")
})

test_that("half a stopping rule, or one with a fixed number, is refused", {
  own <- function(results) NULL
  expect_error(
    stops(),
    "`stop_rule`, `target`, and `first_datasets` are missing"
  )
  expect_error(
    stops(stop_rule = own, first_datasets = 5),
    "`target` is missing.*datasets_needed = 500"
  )
  expect_error(
    stops(stop_rule = own, target = 1),
    "`first_datasets` is missing"
  )
  expect_error(
    stops(
      stop_rule = own,
      target = 1,
      first_datasets = 5,
      datasets_needed = 500
    ),
    "a fixed number .* with `stop_rule`, `target`, and `first_datasets`"
  )
  expect_error(stops(target = 1, datasets_needed = 500), "with `target`")
})

test_that("the parts of a stopping rule are checked", {
  own <- function(results) NULL
  rule <- function(stop_rule = own, target = 1, first_datasets = 2, ...) {
    stops(
      stop_rule = stop_rule,
      target = target,
      first_datasets = first_datasets,
      ...
    )
  }
  for (wrong in list(1.5, 0, NA_real_, numeric())) {
    expect_error(
      stops(datasets_needed = wrong),
      "`datasets_needed` must be whole numbers"
    )
  }
  expect_error(stops(datasets_needed = 5, batch = 0), "`batch` must be")
  expect_error(rule(target = 0), "`target` must be above 0")
  expect_error(rule(first_datasets = 1.5), "`first_datasets` must be whole")
  expect_error(
    rule(mcse_of_means, first_datasets = 1),
    "whole numbers, 2 or more"
  )
  expect_identical(rule(first_datasets = 1)$first, 1)

  expect_error(rule("own"), "`stop_rule` must be a function")
  expect_error(rule(function() 1), "`stop_rule` must be a function")
  expect_error(rule(function(results, limit) 1), "must be a function of")
  expect_type(rule(function(results, target) 1), "list")
  expect_type(rule(function(x, limit = 1, ...) 1), "list")
  expect_error(
    rule(datasets_needed = "500"),
    "`datasets_needed` must be a number"
  )
  two <- function(mcse_now, mcse_target) 1
  expect_error(
    rule(datasets_needed = two),
    "`datasets_needed` must be a number"
  )
  expect_type(rule(datasets_needed = function(...) 1), "list")
})

test_that("a simulation with a mistake is refused, and says which argument", {
  number <- function(n) 1
  same <- function(data) NULL
  refused <- function(why, ...) {
    given <- list(...)
    fine <- list(
      design = create_design(n = 1),
      analyse = same,
      datasets_needed = 1
    )
    given <- c(given, fine[setdiff(names(fine), names(given))])
    call <- as.call(c(quote(simulation), quote(number), given))
    names(call)[2] <- "generate"
    expect_error(eval(call), why)
  }
  refused("`analyse` must be a function", analyse = "same")
  refused("`summarise` must be a function", summarise = "table")
  refused("`methods` must be a list", methods = same)
  refused("argument `m`", design = create_design(n = 1, m = 1))
  smoke <- function(why, ...) refused(why, smoke = list(...))
  refused("`smoke` must be a list", smoke = TRUE)
  smoke("must be a list with `rows`", row = 1)
  smoke("must be a list with `rows`", 1)
  smoke("columns of the design", rows = 1)
  smoke("columns of the design", rows = list(m = 1))
  smoke("no row of the design has `n` = 2", rows = list(n = 1:2))
  smoke("names of `methods`", methods = "mean")
  for (batches in list(1, c(2, 0), 1.5, "2", numeric())) {
    smoke("together 2 or more", batches = batches)
  }
  two <- function(n, k) 1
  expect_error(
    simulation(
      data.frame(n = 1:2, k = 1:2),
      two,
      same,
      datasets_needed = 1,
      smoke = list(rows = list(n = 1, k = 2))
    ),
    "no row of the design has all these"
  )
  expect_error(
    simulation(create_design(n = 1), function(n) 1, same, datasets_needed = 1),
    "a function with a name"
  )
})

test_that("a simulation shows what it would run", {
  sample_of <- function(n) stats::rnorm(n)
  centre <- function(data, method) NULL
  methods <- list(mean = mean, median = stats::median)
  expect_snapshot({
    simulation(
      create_design(n = 1:2),
      sample_of,
      centre,
      datasets_needed = 500,
      methods = methods
    )
    simulation(
      create_design(n = 1),
      sample_of,
      function(data) NULL,
      stop_rule = mcse_of_means,
      target = 0.1,
      first_datasets = 10
    )
  })
})

test_that("a number that is almost whole is refused, and says what to do", {
  design <- function(...) {
    simulation(
      design = create_design(...),
      generate = rnorm,
      analyse = function(data) data,
      datasets_needed = 5
    )
  }
  expect_error(design(n = 0.29 * 100), "28.999999999999996, which is almost 29")
  expect_error(design(n = c(5, 0.29 * 100)), "put `round\\(\\)` around it")
  expect_error(design(n = 5, label_size = 0.29 * 100), "`label_size`")
  # these are what they should be
  for (n in list(29, 29L, round(0.29 * 100), 0.5, 1.0001, 1e15 + 0.5)) {
    expect_s3_class(design(n = c(n, 3)), "simulation")
  }
  expect_s3_class(design(n = 5, mean = 0.1 * 3 - 0.3), "simulation") # near 0
})

test_that("drop_failed is TRUE or FALSE", {
  expect_error(
    simulation(
      create_design(n = 1),
      rnorm,
      function(data) data,
      datasets_needed = 5,
      drop_failed = NA
    ),
    "`drop_failed` must be TRUE or FALSE"
  )
})
