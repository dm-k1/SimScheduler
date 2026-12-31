## The made-up study of local_study(), with its plan in a CSV file
planned_study <- function(
  plan = create_plan(
    create_design(n = c(1, 2)),
    target = c(0.2, 0.4),
    first_datasets = 10,
    batch = 5
  ),
  env = parent.frame()
) {
  study <- local_study(env = env)
  writeLines(
    c(
      fake_code,
      "simulation(",
      "  generate = number,",
      "  analyse = as_it_is,",
      "  stop_rule = mcse,",
      "  summarise = summarise_study",
      ")"
    ),
    study
  )
  write_plan(plan, its_plan(study))
  study
}
its_plan <- function(study) {
  file.path(project_of(study), "plan", "fake.csv")
}

test_that("a study with a plan is the same as one with everything inside", {
  inside <- load_study(local_study())
  planned <- load_study(planned_study())
  expect_identical(planned$names, inside$names)
  expect_identical(make_plan(planned), make_plan(inside))
})

test_that("a plan can be passed as a table", {
  number <- function(n) 1
  same <- function(data) NULL
  plan <- create_plan(create_design(n = 1:2), datasets_needed = 5, batch = 2)
  inside <- simulation(
    create_design(n = 1:2),
    number,
    same,
    datasets_needed = 5,
    batch = 2
  )
  expect_identical(
    make_plan(simulation(plan = plan, generate = number, analyse = same)),
    make_plan(inside)
  )
  # without `batch` it is what simulation() takes itself
  rule <- data.frame(n = 1, target = 1, first_datasets = 7)
  rule <- simulation(
    plan = rule,
    generate = number,
    analyse = same,
    stop_rule = mcse_of_means
  )
  expect_identical(rule$stopping$batch, 7)
})

test_that("a mistake in the plan is found when the study is read", {
  number <- function(n) 1
  same <- function(data) NULL
  refused <- function(why, ...) {
    expect_error(simulation(..., generate = number, analyse = same), why)
  }
  plan <- create_plan(create_design(n = 1), datasets_needed = 5)
  refused("Give a `design` or a `plan`")
  refused(
    "cannot have `design` and `batch` too",
    plan = plan,
    design = 1,
    batch = 2
  )
  refused("cannot have `datasets_needed`", plan = plan, datasets_needed = 5)
  refused("cannot go with `stop_rule`", plan = plan, stop_rule = mcse_of_means)
  refused("must be a CSV file", plan = 5)
  refused("is not there", plan = "plan/nowhere.csv")
  refused("argument `m`", plan = data.frame(n = 1, m = 1, datasets_needed = 5))
})

test_that("a new target needs only the plan, and the saved batches stay", {
  study <- planned_study()
  code <- readLines(study)
  quiet_run(study)
  before <- snapshot(study)
  used <- file.path(project_of(study), "results", "versions", "fake_plan.csv")
  expect_identical(read_plan(used), read_plan(its_plan(study)))

  plan <- read_plan(its_plan(study))
  plan$target <- c(0.1, 0.4)
  write_plan(plan, its_plan(study))
  after <- quiet_run(study)
  expect_identical(after$target, c(0.1, 0.4))
  expect_identical(after$status, c("done", "done"))
  expect_true(all(names(before) %in% names(snapshot(study))))
  expect_identical(readLines(study), code)
  expect_identical(read_plan(used)$target, c(0.1, 0.4))
})

test_that("batches of a study in one file go on with a plan", {
  study <- local_study()
  quiet_run(study)
  before <- saved_batches(study)
  planned <- planned_study()
  file.copy(planned, study, overwrite = TRUE)
  dir.create(dirname(its_plan(study)))
  file.copy(its_plan(planned), its_plan(study))
  expect_no_warning(quiet_run(study))
  expect_identical(saved_batches(study), before)
})

test_that("without a path it is the plan with the study's name, wherever you are", {
  study <- planned_study()
  elsewhere <- withr::local_tempdir()
  dir.create(file.path(elsewhere, "plan"))
  writeLines("wrong", file.path(elsewhere, "plan", "fake.csv"))
  withr::local_dir(elsewhere)
  expect_identical(nrow(load_study(study)$design), 2L)
  change_study(
    study,
    "simulation(",
    "simulation(smoke = list(rows = list(n = 1)),"
  )
  smoke <- suppressMessages(run_simulations(study, mode = "smoke"))
  expect_identical(smoke$task, "number_n1")
  expect_identical(smoke$status, "done")

  unlink(its_plan(study))
  expect_error(load_study(study), "plan/fake.csv.* is not there")
})

test_that("a path is that file and no other, seen from the working folder", {
  study <- planned_study()
  change_study(study, "simulation(", "simulation(plan = 'other/mine.csv',")
  elsewhere <- withr::local_tempdir()
  withr::local_dir(elsewhere)
  expect_error(load_study(study), "other/mine.csv.* is not there")
  write_plan(
    data.frame(n = 5, target = 1, first_datasets = 4),
    "other/mine.csv"
  )
  expect_identical(load_study(study)$design$n, 5)
  smoke <- suppressMessages(run_simulations(study, mode = "smoke"))
  expect_identical(smoke$task, "number_n5")
})
