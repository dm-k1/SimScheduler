## A task as the seeds see it: the function in `generate` and what it gets, and
## the method
task_for_seed <- function(
  arguments = list(n = 10, shape = "normal"),
  method_name = NULL,
  settings = list(),
  generate = function(n, shape) NULL,
  named = "sample_of"
) {
  list(
    row = data.frame(generate = named),
    arguments = c(arguments, method = method_name, settings),
    fns = list(
      generate = generate,
      method = if (!is.null(method_name)) mean,
      settings = settings
    )
  )
}

test_that("the seeds stay what they are: other ones change the results of every study", {
  # when these must change, change `seeds_made_with` too
  task <- task_for_seed()
  bayes <- task_for_seed(
    method_name = "bayes",
    settings = list(scale = 0.5, prior = "normal")
  )
  expect_equal(seed_dataset(0, task, 1:3), c(743448243, 203534032, 453200461))
  expect_equal(seed_dataset(0, bayes, 1:3), seed_dataset(0, task, 1:3))
  expect_equal(seed_analysis(5, 1), 1475832874)
  expect_equal(seed_stopping(0, task), 937888526)
  expect_equal(seed_summarise(0, "table_of"), 1884371858)
})

test_that("a number gives the same seed as an integer and as a double", {
  expect_identical(
    seed_dataset(1e5, task_for_seed(list(n = 1e5)), 1e5),
    seed_dataset(100000L, task_for_seed(list(n = 100000L)), 100000L)
  )
})

test_that("names that look alike do not share seeds", {
  # by chance there are 0 or 1
  repeats <- function(master_seed, n) {
    task <- task_for_seed(list(n = n))
    sum(duplicated(seed_dataset(master_seed, task, 1:20000)))
  }
  expect_lt(repeats(20, 10), 5)
  expect_lt(repeats(147, 100), 5)
})

test_that("only what `generate` gets counts for the data, and the name of each value", {
  seed <- function(...) seed_dataset(0, task_for_seed(...), 1)
  usual <- seed()
  # an argument for only the analysis
  expect_identical(seed(list(n = 10, shape = "normal", alpha = 0.1)), usual)
  with_dots <- function(n, ...) NULL
  expect_false(
    seed(list(n = 10, alpha = 0.1), generate = with_dots) ==
      seed(list(n = 10, alpha = 0.2), generate = with_dots)
  )
  # what the method gets is never for `generate`
  expect_identical(
    seed(
      list(n = 10),
      method_name = "bayes",
      settings = list(scale = 1),
      generate = with_dots
    ),
    seed(list(n = 10), generate = with_dots)
  )
  expect_false(seed(named = "other") == usual)
  either <- function(a, b) NULL
  expect_false(
    seed(list(a = "x"), generate = either) ==
      seed(list(b = "x"), generate = either)
  )
})

test_that("another order of arguments, settings, methods or rows gives the same numbers", {
  code <- "
    sample_of <- function(n, spread) rnorm(n, sd = spread)
    estimate <- function(data, method) {
      list(measured = data.frame(value = method(data)))
    }
    resampled <- function(x, trim, draws) {
      mean(replicate(draws, mean(sample(x, replace = TRUE), trim = trim)))
    }
  "
  results_with <- function(design, methods) {
    study <- local_study(
      design,
      "precision_measure = measure_count(3), batch = 1",
      code,
      generate = "sample_of",
      analyse = "estimate",
      methods = methods
    )
    quiet_run(study)
    results <- as.data.frame(read_results(study))
    results$kind <- ifelse(is.na(results$trim), "median", "resampled")
    columns <- c("n", "spread", "kind", "trim", "draws", "dataset", "value")
    results <- results[do.call(order, unname(results[columns])), columns]
    rownames(results) <- NULL
    list(results = results, files = saved_files(study))
  }
  one <- results_with(
    "n = c(5, 8), spread = c(1, 2)",
    "list(
      resampled = create_method(resampled, trim = c(0, 0.2), draws = 4),
      median = function(x) median(x)
    )"
  )
  other <- results_with(
    "spread = c(2, 1), n = c(8, 5)",
    "list(
      median = function(x) median(x),
      resampled = create_method(resampled, draws = 4, trim = c(0.2, 0))
    )"
  )
  expect_identical(other$results, one$results)
  # the names are as they are written
  expect_true(any(grepl(
    "sample_of_n5_spread1/resampled_trim0_draws4",
    one$files
  )))
  expect_true(any(grepl(
    "sample_of_spread1_n5/resampled_draws4_trim0",
    other$files
  )))
})

test_that("every method starts its analysis at the same random numbers", {
  drawn <- function(methods = NULL) {
    study <- local_study(
      "n = 3",
      "precision_measure = measure_count(4), batch = 2",
      "
      sample_of <- function(n) rnorm(n)
      noise <- function(x, scale = 1) scale * rnorm(1)
      later <- function(x) { rnorm(1); rnorm(1) }
      with_method <- function(data, method) {
        list(measured = data.frame(value = method(data), first = data[1]))
      }
      without <- function(data) {
        list(measured = data.frame(value = noise(data), first = data[1]))
      }",
      generate = "sample_of",
      analyse = if (is.null(methods)) "without" else "with_method",
      methods = methods
    )
    quiet_run(study)
    read_results(study)
  }
  results <- drawn(
    "list(a = noise, b = noise, later = later,
      scaled = create_method(noise, scale = c(1, 10)))"
  )
  by <- split(results$value, results$method)
  expect_identical(by$b, by$a)
  expect_identical(by$scaled_scale1, by$a)
  expect_equal(by$scaled_scale10, 10 * by$a)
  expect_false(any(by$later == by$a))
  # as without methods, and not the numbers that made the data
  alone <- drawn()
  expect_identical(alone$value, by$a)
  expect_false(any(alone$value == alone$first))
})

test_that("the name of the study is in no seed", {
  code <- "
    number <- function(n) rnorm(n)
    as_it_is <- function(data) list(measured = data.frame(value = data))
    drawn <- function(results) runif(1)
    summarise_study <- function(results) rnorm(1)
  "
  outcome <- function(name) {
    study <- local_study(
      "n = 1",
      "precision_measure = create_measure(drawn)(2), first_datasets = 2, batch = 2",
      code,
      name = name
    )
    progress <- quiet_run(study)
    list(progress$precision, read_results(study), summarise_results(study))
  }
  expect_identical(outcome("one"), outcome("other"))
})

test_that("a study can be renamed with its saved batches, and goes on", {
  study <- local_study(
    "n = c(1, 2)",
    "precision_measure = measure_count(2), batch = 1"
  )
  quiet_run(study)
  renamed <- file.path(dirname(study), "renamed")
  file.rename(code_file(study), code_file(renamed))
  file.rename(study, renamed)
  before <- snapshot(renamed)
  change_study(
    renamed,
    "precision_measure = measure_count(2), batch = 1",
    "precision_measure = measure_count(3), batch = 1"
  )
  expect_no_warning(quiet_run(renamed))
  expect_true(all(names(before) %in% names(snapshot(renamed))))
  whole <- local_study(
    "n = c(1, 2)",
    "precision_measure = measure_count(3), batch = 1"
  )
  quiet_run(whole)
  expect_identical(read_results(renamed), read_results(whole))
})

test_that("every argument of a task is one of `generate`, so each task has data of its own", {
  code <- "
    number <- function(n) rnorm(1)
    as_it_is <- function(data, alpha) list(measured = data.frame(value = data))
  "
  study <- local_study(
    "n = 1, alpha = c(0.1, 0.2)",
    "precision_measure = measure_count(2)",
    code
  )
  expect_error(
    quiet_run(study),
    "`number\\(\\)` has no argument `alpha`.*create_analysis\\(\\)"
  )
})

test_that("the three ways to write a plan give the same seeds and names", {
  outcome <- function(study) {
    progress <- quiet_run(study)
    list(
      progress$setting,
      progress$asked_for,
      as.data.frame(read_results(study))
    )
  }
  stopping <- "precision_measure = measure_count(3)"
  values <- outcome(local_study("n = c(1, 2)", stopping))
  tasks <- "tasks = list(create_task(n = 1), create_task(n = 2))"
  expect_identical(outcome(local_study(tasks, stopping)), values)
  planned <- planned_study(create_plan(
    generate = "number",
    tasks = create_task(n = 1:2),
    precision_measure = measure_count(3)
  ))
  expect_identical(outcome(planned), values)
})

test_that("the seed of `summarise` follows from the name of its function", {
  named <- function(summarise) {
    study <- local_study(
      "n = 1",
      "precision_measure = measure_count(1), batch = 1",
      name = "one"
    )
    change_study(study, "summarise = summarise_study", summarise)
    opened_study(study)$simulation$names$summarise
  }
  expect_identical(named("summarise = summarise_study"), "summarise_study")
  expect_identical(named("summarise = stats::median"), "median")
  nameless <- simulation_described(
    generate = rnorm,
    tasks = create_task(n = 1),
    analyse = function(data) NULL,
    precision_measure = measure_count(1),
    summarise = function(results) 1
  )
  expect_identical(nameless$names$summarise, "summarise")
})

test_that("only the functions for the seeds make one", {
  package <- asNamespace("SimScheduler")
  functions <- Filter(is.function, as.list(package, all.names = TRUE))
  uses <- function(fn) {
    any(all.names(body(fn)) %in% c("seeds_from", "alphabetical_name"))
  }
  expect_setequal(
    names(Filter(uses, functions)),
    c(
      "seed_dataset",
      "seed_analysis",
      "seed_stopping",
      "seed_summarise",
      "name_of_data"
    )
  )
})

test_that("a target function and summarise_study() do not depend on RNGkind()", {
  code <- "
    number <- function(n) rnorm(n)
    as_it_is <- function(data) list(measured = data.frame(value = data))
    drawn <- function(results) runif(1)
    summarise_study <- function(results) rnorm(1)
  "
  both <- function() {
    study <- local_study(
      "n = 1",
      "precision_measure = create_measure(drawn)(2), first_datasets = 2, batch = 2",
      code
    )
    c(quiet_run(study)$precision, summarise_results(study))
  }
  usual <- both()
  withr::local_seed(1) # a state to go back to, or the other generator stays
  withr::local_seed(1, .rng_kind = "L'Ecuyer-CMRG")
  expect_identical(both(), usual)
})

test_that("a seed gives the same numbers with other generators, and leaves the random state", {
  before <- from_seed(1, c(rnorm(2), sample(10)))
  withr::local_seed(1) # a state to go back to, or the other generator stays
  withr::local_seed(
    1,
    .rng_kind = "L'Ecuyer-CMRG",
    .rng_normal_kind = "Box-Muller"
  )
  state <- .Random.seed
  expect_identical(from_seed(1, c(rnorm(2), sample(10))), before)
  expect_identical(.Random.seed, state)
})

test_that("the master seed is one that R can use", {
  expect_error(check_master_seed(1.5), "whole number")
  expect_error(check_master_seed(3e9), "at most 2147483647")
  expect_error(check_master_seed(-3e9), "at most 2147483647")
})

test_that("a name has its arguments in alphabetical order, the same on every computer", {
  expect_identical(
    alphabetical_name("f", list(n = 10, Beta = 0.5, alpha = "x")),
    "f(Beta=0.5, alpha=x, n=10)"
  )
  expect_identical(alphabetical_name("f", list()), "f()")
})

test_that("a value is written in one way, whatever the options are", {
  withr::local_options(OutDec = ",", scipen = -9, digits = 3)
  expect_identical(
    alphabetical_name("f", list(a = 100000L, b = TRUE, c = 1 / 3)),
    "f(a=100000, b=TRUE, c=0.333333333333333)"
  )
  expect_identical(alphabetical_name("f", list(a = 1e5)), "f(a=100000)")
})

test_that("a name gives the first 31 bits of its MD5 sum", {
  sum <- digest::digest("a/1", "md5", serialize = FALSE)
  bits <- strtoi(substr(sum, 1, 7), 16L) *
    8 +
    strtoi(substr(sum, 8, 8), 16L) %/% 2
  expect_identical(seeds_from("a", 1), as.integer(bits))
  expect_length(seeds_from("a", 1:3), 3)
})
