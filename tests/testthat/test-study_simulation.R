test_that("a simulation with a mistake is refused, and says which argument", {
  number <- function(n) 1
  same <- function(data) NULL
  refused <- function(why, ..., analyse = same) {
    expect_error(
      simulation_described(
        ...,
        generate = number,
        analyse = analyse,
        tasks = create_task(n = 1),
        precision_measure = measure_count(1)
      ),
      why
    )
  }
  refused("no function `no_such\\(\\)` for `analyse`", analyse = "no_such")
  refused("`analyse` must be a function", analyse = 5)
  refused("`analyse` is missing", analyse = NULL)
  refused("`summarise` must be a function", summarise = 5)
  refused("`methods` must be a list", methods = same)
  refused("unused argument", size = 1)
  refused("`drop_failed` must be TRUE or FALSE", drop_failed = NA)
  with_generate <- function(why, ...) {
    expect_error(
      simulation_described(
        ...,
        analyse = same,
        precision_measure = measure_count(1)
      ),
      why
    )
  }
  with_generate("a function with a name", generate = function(n) 1)
  with_generate("must be a function", generate = 5)
  with_generate("`generate` is missing", tasks = create_task(n = 1))
})

test_that("two functions for the analysis are not mixed up", {
  number <- function(n) 1
  analyse <- function(data) NULL
  expect_error(
    simulation_described(
      tasks = list(create_task(n = 1), create_task(n = 2, .analyse = analyse)),
      generate = number,
      analyse = function(data) 5,
      precision_measure = measure_count(1)
    ),
    "Two functions for `analyse`"
  )
})

test_that("a number that is almost whole is refused, and says what to do", {
  made <- function(...) {
    simulation_described(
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

## ---- Running it -------------------------------------------------------------

## The same small study, with its functions here, and in a file
in_session <- "
draw <- function(n) rnorm(n)
make <- function(n) draw(n)
centre <- function(data, method) list(measured = data.frame(value = method(data)))
compared <- list(mean = function(x) mean(x), median = function(x) median(x))
table_of <- function(results) aggregate(value ~ method, results, mean)
"
env_with <- function(code = in_session) {
  env <- new.env(parent = globalenv())
  eval(parse(text = code), env)
  env
}
run_here <- function(call, env = env_with()) suppressMessages(eval(call, env))

test_that("a call, a plan in R, and a CSV file with an R file give the same results", {
  withr::local_dir(withr::local_tempdir())
  progress <- run_here(quote(SimScheduler::simulation(
    generate = make,
    analyse = centre,
    tasks = SimScheduler::create_task(n = c(5, 20)),
    precision_measure = SimScheduler::measure_mcse(0.1),
    methods = compared,
    summarise = table_of,
    first_datasets = 10,
    study = "direct",
    workers = 0
  )))
  expect_identical(progress$status, rep("done", 4))
  writeLines(in_session, "functions.R")
  plan <- run_here(quote(SimScheduler::create_plan(
    generate = make,
    analyse = centre,
    tasks = SimScheduler::create_task(n = c(5, 20)),
    precision_measure = SimScheduler::measure_mcse(0.1),
    methods = compared,
    summarise = table_of,
    first_datasets = 10
  )))
  env <- env_with()
  env$plan <- plan
  run_here(quote(SimScheduler::simulation(plan, workers = 0)), env)
  plan$rfile <- "functions.R"
  write_plan(plan, "plan/from_csv.csv")
  suppressMessages(simulation("plan/from_csv.csv", workers = 0))

  direct <- read_results("direct")
  # without a name or a CSV file it is called `study`
  expect_identical(read_results("study"), direct)
  expect_identical(read_results("from_csv"), direct)
  expect_identical(read_results("plan/from_csv.csv"), direct)
  tables <- lapply(c("direct", "study", "from_csv"), summarise_results)
  expect_identical(tables[[2]], tables[[1]])
  expect_identical(tables[[3]], tables[[1]])
  # and one goes on with the batches of the other
  write_plan(plan, "plan/direct.csv")
  before <- saved_batches("./batches/direct")
  expect_no_warning(suppressMessages(
    simulation("plan/direct.csv", workers = 0)
  ))
  expect_identical(saved_batches("./batches/direct"), before)
})

test_that("several studies run at once, each on its own", {
  one <- local_study(name = "one")
  two <- local_study(
    "n = 3",
    "precision_measure = measure_count(4)",
    name = "two"
  )
  plans <- lapply(list(one, two), plan_of)
  plans[[1]]$rfile <- code_file(one)
  plans[[2]]$rfile <- code_file(two)
  withr::local_dir(withr::local_tempdir())
  progress <- suppressMessages(simulation(plans, workers = 0, seed = 12))
  expect_identical(progress$study, c("one", "one", "two"))
  expect_identical(progress$status, rep("done", 3))
  files <- list.files("results/per_dataset")
  expect_identical(files, c("one.csv", "two.csv"))
  # the same as apart, with the seed of the run
  quiet_run(one, seed = 12)
  expect_identical(read_results("one"), read_results(one))
  # also as files
  write_plan(plans[[1]], "plan/one.csv")
  write_plan(plans[[2]], "plan/two.csv")
  again <- suppressMessages(simulation(
    c("plan/one.csv", "plan/two.csv"),
    workers = 0,
    seed = 12
  ))
  expect_identical(again$asked_for, progress$asked_for)
  # another seed is refused, and the names must differ
  expect_error(
    suppressMessages(simulation("plan/one.csv", workers = 0)),
    "master seed 12, not 0"
  )
  plans[[2]]$study <- "ONE"
  expect_error(simulation(plans), "Two plans are the study")
  expect_error(simulation(list()), "`plan` is empty")
})
