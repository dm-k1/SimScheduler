number <- function(n) 1
same <- function(data) NULL

test_that("a study with a plan is the same as one with everything inside", {
  inside <- load_study(local_study())
  planned <- load_study(planned_study())
  expect_identical(planned$names, inside$names)
  expect_identical(planned$plan, inside$plan)
  expect_identical(make_plan(planned), make_plan(inside))
})

test_that("a plan can be passed as a table", {
  plan <- create_plan(
    generate = number,
    tasks = create_task(n = 1:2),
    precision_measure = measure_count(5),
    batch = 2
  )
  inside <- simulation(
    generate = number,
    tasks = create_task(n = 1:2),
    analyse = same,
    precision_measure = measure_count(5),
    batch = 2
  )
  expect_identical(
    make_plan(simulation(plan = plan, analyse = same)),
    make_plan(inside)
  )
  # also with its analysis
  plan$analyse <- "same"
  expect_identical(make_plan(simulation(plan = plan)), make_plan(inside))
  # an empty cell or column is the default
  plan <- plan[setdiff(names(plan), c("batch", "first_datasets", "analyse"))]
  plan$precision_measure[2] <- "measure_mcse"
  plan$first_datasets <- NA
  made <- make_plan(simulation(plan = plan, analyse = same))
  expect_identical(made$first, c(0, 100))
  expect_identical(made$batch, c(50, 50))
})

test_that("a mistake in the plan is found when the study is read", {
  refused <- function(why, ..., analyse = same) {
    expect_error(simulation(..., analyse = analyse), why)
  }
  plan <- create_plan(
    generate = number,
    tasks = create_task(n = 1),
    precision_measure = measure_count(5)
  )
  refused("Give `generate` and `tasks`")
  refused(
    "cannot have `tasks` and `batch` too",
    plan = plan,
    tasks = create_task(n = 1),
    batch = 2
  )
  refused("cannot have `generate`", plan = plan, generate = number)
  refused(
    "cannot have `precision_measure`",
    plan = plan,
    precision_measure = measure_count(5)
  )
  refused("cannot have `drop_failed`", plan = plan, drop_failed = TRUE)
  refused("must be a CSV file", plan = 5)
  refused("is not there", plan = "plan/nowhere.csv")
  refused("`analyse` is missing", plan = plan, analyse = NULL)
  with <- function(why, ...) refused(why, plan = cbind(plan, ...))
  with("`analyse` is in the plan for every task", analyse = "same")
  with("`drop_failed` must be TRUE or FALSE", drop_failed = "yes")
  with("`taget`, which is no option", taget = 1)
  with("`n`, which is no option", n = 1)
  with("`arg_numer_n`, which is no option", arg_numer_n = 1)
  with("no argument `m`", arg_number_m = 1)
  change <- function(why, column, value) {
    plan[[column]] <- value
    plan$first_datasets <- NULL
    refused(why, plan = plan)
  }
  change("no column `task`", "task", NULL)
  change("`task` must be whole", "task", 1.5)
  change("no column `generate`", "generate", NULL)
  change("no column `target`", "target", NULL)
  change("`generate` in the plan is empty", "generate", NA)
  change(
    "no function `measure_mean\\(\\)`",
    "precision_measure",
    "measure_mean"
  )
  change("`same\\(\\)` is no measure", "precision_measure", "same")
  change("must be whole", "target", 1.5)
  change("`batch` must be whole", "batch", 0)
  two <- rbind(plan, plan)
  two$drop_failed <- c(TRUE, FALSE)
  refused("same in every row", plan = two)
  plan$generate <- "numbr"
  names(plan)[names(plan) == "arg_number_n"] <- "arg_numbr_n"
  refused("no function `numbr\\(\\)`, which the plan names", plan = plan)
})

test_that("tasks can have different functions, each with its own columns", {
  code <- paste(
    fake_code,
    "
    count <- function(k) rpois(1, k)
    twice <- function(data) list(measured = data.frame(value = 2 * data))
    summarise_study <- function(results) NULL
    "
  )
  study <- local_study(
    "tasks = list(
      create_task(n = 1),
      create_task(k = 3, .generate = count),
      create_task(n = 2, .analyse = twice, .precision_measure = measure_count(4))
    )",
    "precision_measure = measure_count(3)",
    code
  )
  progress <- quiet_run(study)
  expect_identical(progress$setting, c("number_n1", "count_k3", "number_n2"))
  expect_equal(progress$asked_for, c(3, 3, 4))
  results <- read_results(study)
  expect_identical(results$k[results$setting == "count_k3"], c(3, 3, 3))
  data <- quiet_rerun(study, "number_n2", 1)$data[[1]]
  found <- results$value[results$setting == "number_n2" & results$dataset == 1]
  expect_identical(found, 2 * data)
})

test_that("a long name that can mean two things is refused", {
  make <- function(data_n) NULL
  make_data <- function(n) NULL
  plan <- data.frame(
    task = 1:2,
    generate = c("make", "make_data"),
    arg_make_data_n = 1,
    precision_measure = "measure_count",
    target = 5
  )
  expect_error(
    simulation(plan = plan, analyse = same),
    "can be an argument of `make\\(\\)` or `make_data\\(\\)`"
  )
  # with one of them it is clear
  one <- simulation(plan = plan[2, ], analyse = same)
  expect_identical(arguments_of(make_plan(one), 1), list(n = 1))
  # a value in the row of another function
  other <- function(k) NULL
  plan$generate <- c("other", "make_data")
  expect_error(
    simulation(plan = plan, analyse = same),
    "in row 1, but `generate` is another function"
  )
})

test_that("a function of the plan is not taken from the session", {
  withr::defer(rm(list = "only_in_session", envir = globalenv()))
  assign("only_in_session", function(n) 1, globalenv())
  study <- planned_study(create_plan(
    generate = "only_in_session",
    tasks = create_task(n = 1),
    precision_measure = measure_count(5)
  ))
  said <- expect_error(load_study(study))
  expect_match(conditionMessage(said$parent), "no function `only_in_session")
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
  expect_identical(nrow(load_study(study)$plan), 2L)
  smoke <- suppressMessages(run_simulations(study, mode = "smoke"))
  expect_identical(smoke$setting, c("number_n1", "number_n2"))
  expect_identical(smoke$status, c("done", "done"))
  expect_equal(smoke$asked_for, c(3, 3))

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
    create_plan(
      generate = number,
      tasks = create_task(n = 5),
      precision_measure = measure_own(1),
      first_datasets = 4
    ),
    "other/mine.csv"
  )
  expect_identical(load_study(study)$plan$arg_number_n, 5)
  smoke <- suppressMessages(run_simulations(study, mode = "smoke"))
  expect_identical(smoke$setting, "number_n5")
})
