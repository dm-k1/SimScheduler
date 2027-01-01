test_that("the functions must take the arguments of the plan", {
  refused <- function(why, ...) {
    said <- expect_error(open_study(local_study(...)), "fake cannot be read")
    expect_match(conditionMessage(said$parent), why)
  }
  refused(
    "has no argument `m`",
    "m = 1",
    "precision_measure = measure_count(1), batch = 1"
  )
  refused(
    "no value for the argument `n`",
    "",
    "precision_measure = measure_count(1), batch = 1"
  )
  needs_more <- sub(
    "function(data)",
    "function(data, times)",
    fake_code,
    fixed = TRUE
  )
  refused("no value for the argument `times`", code = needs_more)
  f <- function(a, b = 1, dataset) NULL
  expect_length(lacking_values(f, "a"), 0)
  expect_identical(lacking_values(f, "b"), "a")
  expect_length(lacking_values(function(...) NULL, "a"), 0)
})

test_that("an argument is not taken for one with a longer name", {
  check <- function(fn, given) check_not_shortened(fn, given, "task")
  expect_error(
    check(function(data, n_draws = 100, ...) NULL, c("data", "n")),
    "use the argument `n` as `n_draws`"
  )
  # R does this only before the dots, and only when it has nothing else for it
  expect_null(check(function(data, ..., n_draws = 100) NULL, c("data", "n")))
  expect_null(check(
    function(data, n = 1, n_draws = 2, ...) NULL,
    c("data", "n")
  ))
  expect_null(check(function(n_draws, ...) NULL, c("n", "n_draws")))
})

test_that("a function gets the arguments that it takes, and with dots all but the dataset's number", {
  arguments <- list(n = 1, q = 2, dataset = 3)
  expect_identical(arguments_for(function(n, m) NULL, arguments), arguments[1])
  expect_identical(
    arguments_for(function(n, ...) NULL, arguments),
    arguments[1:2]
  )
  expect_identical(
    arguments_for(function(dataset, ...) NULL, arguments),
    arguments
  )
})

test_that("a file must have one simulation()", {
  study <- local_study()
  lines <- readLines(study)
  writeLines(fake_code, study)
  expect_error(read_study(study), "one `simulation\\(\\)`, not 0")
  writeLines(c(lines, lines), study)
  expect_error(read_study(study), "one `simulation\\(\\)`, not 2")
  # one that is made outside a study's file does not count
  simulation(
    generate = Sys.time,
    analyse = function(data) NULL,
    precision_measure = measure_count(1),
    batch = 1
  )
  writeLines(lines, study)
  expect_length(read_study(study)$arguments, 2)
  # nothing is kept of what was made or read
  expect_null(being_loaded$found)
})

test_that("the functions find the master seed, and only the study's own objects", {
  study <- local_study(code = paste(fake_code, "own_seed <- master_seed + 1L"))
  expect_identical(read_study(study, seed = 3)$functions$own_seed, 4L)
  expect_false(exists("own_seed", globalenv()))
})

test_that("a study can be named from its project folder and from the folder around it", {
  study <- example_study(file.path(withr::local_tempdir(), "project"))
  project <- project_of(study)
  dir.create(file.path(project, "t_interval")) # not taken for the study
  same <- quiet_rerun(study, "sample_of_normal_n10_mean1", 1)
  for (folder in c(project, dirname(project))) {
    withr::with_dir(
      folder,
      expect_identical(
        quiet_rerun("t_interval", "sample_of_normal_n10_mean1", 1)$data,
        same$data
      )
    )
  }
  withr::with_dir(
    project,
    expect_error(rerun_datasets("no_study", "a", 1), "0 studies are called")
  )
  expect_error(
    rerun_datasets(read_study(study), "a", 1),
    "its name or its file"
  )
})

test_that("the file must be in a folder studies/, because all is saved next to it", {
  study <- local_study()
  project <- project_of(study)
  dir.create(file.path(project, "mine"))
  mine <- file.path(project, "mine", "fake.R")
  text <- file.path(project, "studies", "fake.txt")
  file.copy(study, c(mine, text))
  for (file in c(mine, text)) {
    for (mode in c("full", "smoke")) {
      expect_error(
        quiet_run(file, mode = mode),
        "must be in a folder .*studies"
      )
    }
  }
  expect_false(dir.exists(file.path(project, "batches")))
  # from inside that folder, where the path does not name it
  withr::local_dir(file.path(project, "studies"))
  expect_identical(quiet_run("fake.R")$status, c("done", "done"))
  expect_true(dir.exists(file.path(project, "batches", "fake")))
})
