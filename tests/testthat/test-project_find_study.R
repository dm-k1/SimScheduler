test_that("a study is found by its name, its folder in batches/ and its CSV file", {
  study <- planned_study()
  quiet_run(study)
  results <- read_results(study)
  elsewhere <- withr::local_tempdir()
  withr::with_dir(elsewhere, {
    expect_identical(read_results(study), results)
    expect_error(read_results("fake"), "There is no study .*fake")
  })
  withr::local_dir(project_of(study))
  expect_identical(read_results("fake"), results)
  expect_identical(read_results("batches/fake/"), results)
  expect_identical(read_results("plan/fake.csv"), results)
  expect_error(read_results("other"), "It has the studies .*fake")
  expect_error(read_results(5), "must be the name of a study")
  expect_error(read_results("plan/other.csv"), "is not there")
})

test_that("by its name it is as in the last run, and by its CSV as it is now", {
  study <- planned_study()
  quiet_run(study)
  withr::local_dir(project_of(study))
  plan <- read_plan("plan/fake.csv")
  plan$target <- 100
  plan$label_kind <- "new"
  write_plan(plan, "plan/fake.csv")
  expect_null(read_results("fake")$kind)
  expect_identical(unique(read_results("plan/fake.csv")$kind), "new")
})

test_that("a run that stops because the code changed leaves the saved study as it was", {
  study <- planned_study()
  quiet_run(study)
  file <- file.path(study, "study.rds")
  before <- tools::md5sum(file)
  change_study(study, "sd = n", "sd = 2 * n")
  plan <- read_plan(its_plan(study))
  plan$target <- 100
  write_plan(plan, its_plan(study))
  expect_error(quiet_run(study), "Nothing was run")
  expect_identical(tools::md5sum(file), before)
})

test_that("the R file is looked up in the project folder, and next to the CSV file", {
  study <- planned_study()
  withr::local_dir(project_of(study))
  dir.create("sent")
  file.copy(c(code_file(study), its_plan(study)), "sent")
  elsewhere <- withr::local_tempdir()
  sent <- normalizePath("sent", "/")
  withr::local_dir(elsewhere)
  progress <- suppressMessages(
    simulation(file.path(sent, "fake.csv"), workers = 0)
  )
  expect_identical(progress$status, c("done", "done"))
  # also when it is read by its name later
  expect_identical(
    nrow(read_results("fake")),
    as.integer(sum(progress$asked_for))
  )
  unlink(file.path(sent, "fake.R"))
  said <- expect_error(
    simulation(file.path(sent, "fake.csv")),
    "no file .*studies/fake.R"
  )
  expect_match(conditionMessage(said), "sent/fake.R", fixed = TRUE)
})

test_that("with an R file everything must have a name", {
  withr::local_dir(withr::local_tempdir())
  writeLines("number <- function(n) 1", "functions.R")
  number <- function(n) 1
  expect_error(
    simulation(
      generate = number,
      analyse = function(data) NULL,
      tasks = create_task(n = 1),
      precision_measure = measure_count(1),
      rfile = "functions.R"
    ),
    "With `rfile`, `analyse` must have a name"
  )
})

test_that("the name of a study can be that of a folder, and comes from the plan, the call or the CSV", {
  plan <- data.frame(
    task = 1,
    generate = "number",
    analyse = "same",
    precision_measure = "measure_count",
    target = 1
  )
  name <- function(plan, ...) project_given(plan, env = globalenv(), ...)$name
  expect_identical(name(plan), "study")
  expect_identical(name(plan, study = "mine"), "mine")
  expect_identical(name(cbind(study = "its own", plan)), "its own")
  file <- file.path(withr::local_tempdir(), "from csv.csv")
  write_plan(plan, file)
  expect_identical(name(file), "from csv")
  # a number in a CSV is a name too
  write_plan(cbind(study = "b", plan), file)
  writeLines(sub("^b,", "2026,", readLines(file)), file)
  expect_identical(name(file), "2026")
  for (wrong in c("a/b", "..", "a:b", "a\\b")) {
    expect_error(name(plan, study = wrong), "is the name of a folder")
  }
  expect_error(name(plan, study = 5), "must be one text")
})
