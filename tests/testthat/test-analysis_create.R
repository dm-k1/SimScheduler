## What the analysis gets: only what the user says

fit <- function(data, truth, runs = 3) NULL

test_that("an analysis says what it gets", {
  made <- create_analysis(fit, .from_generate = c(truth = "beta"), runs = 5)
  expect_identical(made$name, "fit")
  expect_identical(made$values, list(runs = 5))
  expect_identical(made$from_generate, c(truth = "beta"))
  same_name <- create_analysis(fit, .from_generate = "truth")
  expect_identical(same_name$from_generate, c(truth = "truth"))
  expect_identical(create_analysis("fit", runs = 1)$name, "fit")
  expect_output(print(made), "fit\\(\\).*truth = beta.*runs = 5")
})

test_that("a mistake in it is found at once", {
  refused <- function(why, ...) expect_error(create_analysis(fit, ...), why)
  refused("no argument `m`", m = 1)
  refused("no argument `m`", .from_generate = "m")
  refused("one value.*create_method", runs = c(1, 2))
  refused("is NA.*leave it out", runs = NA)
  refused("given twice", runs = 1, runs = 2)
  refused("needs a name", 5)
  refused("two values", truth = 1, .from_generate = c(truth = "beta"))
  refused("two values", .from_generate = c(truth = "beta", truth = "n"))
  refused("SimScheduler gives .* itself", data = 1)
  refused("only be text", runs = mean)
  refused("names of arguments", .from_generate = 1)
  refused("names of arguments", .from_generate = NA_character_)
  refused("names of arguments", .from_generate = "a, b")
  expect_error(create_analysis(1), "must be a function, or its name")
})

make <- function(n, beta = 0) rnorm(n, beta)
described <- function(analyse, ..., tasks = create_task(n = 5, beta = 2)) {
  simulation_described(
    generate = make,
    analyse = analyse,
    tasks = tasks,
    precision_measure = measure_count(5),
    ...
  )
}

test_that("nothing reaches the analysis because its name is the same", {
  shares <- function(data, beta = 0.05) NULL
  expect_error(described(shares), "both have an argument `beta`.*from_generate")
  expect_no_error(described(create_analysis(shares, .from_generate = "beta")))
  expect_no_error(described(create_analysis(shares, beta = 0.1)))
  # also when the plan gives it no value
  expect_error(
    described(shares, tasks = create_task(n = 5)),
    "both have an argument `beta`"
  )
  # the number of the dataset is for both
  numbered <- function(data, dataset) NULL
  expect_no_error(described(numbered))
})

test_that("a value that it needs and does not get is an error", {
  needs <- function(data, truth) NULL
  expect_error(described(needs), "no value for.*`truth`.*from_generate")
  # the setting does not give it either
  expect_error(
    described(
      create_analysis(needs, .from_generate = c(truth = "beta")),
      tasks = create_task(n = 5)
    ),
    "no value for.*`truth`"
  )
  expect_error(
    described(create_analysis(needs, .from_generate = c(truth = "gamma"))),
    "has no argument `gamma`"
  )
})

received <- "
number <- function(n, k = 1) rnorm(1, sd = n)
all_it_gets <- function(data, ...) {
  got <- list(...)
  list(
    measured = data.frame(value = data),
    other = data.frame(got = paste0(names(got), '=', unlist(got), collapse = ' '))
  )
}
mcse <- function(results) sd(results$value) / sqrt(nrow(results))
"

test_that("with ... it gets only what is assigned, and the results keep quiet about it", {
  study <- local_study(
    "tasks = create_task(n = 2, k = 7)",
    "precision_measure = measure_count(2), batch = 2",
    received,
    analyse = "create_analysis(all_it_gets, .from_generate = c(size = 'n'), runs = 5)"
  )
  quiet_run(study)
  results <- read_results(study)
  expect_identical(unique(results$got), "runs=5 size=2")
  expect_false(any(c("runs", "size") %in% names(results)))
  # no dataset is another one for it
  plain <- local_study(
    "tasks = create_task(n = 2, k = 7)",
    "precision_measure = measure_count(2), batch = 2",
    received,
    analyse = "all_it_gets"
  )
  quiet_run(plain)
  expect_identical(read_results(plain)$value, results$value)
  again <- quiet_rerun(study, "number_n2_k7", 1)
  expect_identical(again$results$got, "runs=5 size=2")
})

test_that("another value later counts as changed code", {
  study <- local_study(
    "tasks = create_task(n = 2, k = 7)",
    "precision_measure = measure_count(2), batch = 2",
    received,
    analyse = "create_analysis(all_it_gets, .from_generate = c(size = 'n'), runs = 5)"
  )
  quiet_run(study)
  before <- snapshot(study)
  expect_no_error(quiet_run(study))
  # the order says nothing
  change_study(
    study,
    ".from_generate = c(size = 'n'), runs = 5",
    "runs = 5, .from_generate = c(size = 'n')"
  )
  expect_no_error(quiet_run(study))
  change_study(study, "runs = 5", "runs = 6")
  expect_error(quiet_run(study), "number_n2_k7: arguments")
  change_study(study, "runs = 6", "runs = 5")
  change_study(study, "size = 'n'", "size = 'k'")
  expect_error(quiet_run(study), "number_n2_k7: arguments")
  expect_identical(snapshot(study), before)
})

test_that("the plan shows all that is assigned, and a CSV gives the same", {
  both <- create_analysis(
    "fit",
    .from_generate = c("n", truth = "beta"),
    runs = 5,
    way = "slow"
  )
  plan <- create_plan(
    generate = make,
    analyse = both,
    tasks = list(
      create_task(n = c(5, 6), beta = 2, .label_kind = "a"),
      create_task(n = 7, .analyse = "other")
    ),
    precision_measure = measure_count(5)
  )
  expect_identical(
    names(plan)[1:9],
    c(
      "task",
      "generate",
      "arg_make_n",
      "arg_make_beta",
      "label_kind",
      "analyse",
      "arg_fit_runs",
      "arg_fit_way",
      "from_generate"
    )
  )
  expect_identical(plan$task, c(1, 1, 2))
  expect_identical(plan$analyse, c("fit", "fit", "other"))
  expect_identical(plan$from_generate, c(rep("n, truth = beta", 2), NA))
  expect_identical(plan$arg_fit_runs, c(5, 5, NA))

  file <- withr::local_tempfile(fileext = ".csv")
  write_plan(plan, file)
  fit <- function(data, n, truth = 0, runs, way) NULL
  other <- function(data) NULL
  read <- simulation_described(plan = file)
  rows <- make_plan(read)
  expect_identical(
    functions_of(rows[2, ], read)$assigned,
    list(n = 6, runs = 5, truth = 2, way = "slow")
  )
  expect_length(functions_of(rows[3, ], read)$assigned, 0)

  # the same inside simulation(), or next to a plan without `analyse`
  without <- create_plan(
    generate = make,
    tasks = create_task(n = 5),
    precision_measure = measure_count(5)
  )
  beside <- simulation_described(
    plan = without,
    analyse = create_analysis(fit, n = 1, runs = 5, way = "b")
  )
  expect_identical(beside$plan$arg_fit_runs, 5)
  expect_identical(
    functions_of(make_plan(beside), beside)$assigned,
    list(n = 1, runs = 5, way = "b")
  )
})

test_that("a CSV that is changed by hand is checked", {
  fit <- function(data, runs = 1) NULL
  plan <- create_plan(
    generate = make,
    analyse = create_analysis(fit, runs = 5),
    tasks = create_task(n = 5),
    precision_measure = measure_count(5)
  )
  with <- function(why, ...) {
    plan[...names()] <- list(...)
    expect_error(simulation_described(plan = plan), why)
  }
  with("no argument `steps`", arg_fit_steps = 2)
  with("no argument `m`", from_generate = "steps = m")
  with("no argument `truth`", from_generate = "truth = n")
  with("two values", from_generate = "runs = n")
  with("from_generate.*such as", from_generate = "a = b = c")
  with("from_generate.*such as", from_generate = "a,, b")
})
