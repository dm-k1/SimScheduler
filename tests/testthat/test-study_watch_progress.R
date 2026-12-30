test_that("it shows a run once when there is no terminal", {
  study <- local_study()
  quiet_run(study)
  lines <- capture.output(watch_progress(project_of(study), once = TRUE))
  expect_match(lines[1], "^Run: finished at ")
  expect_match(lines, "fake/?.* 2 of 2 groups done", all = FALSE)
  expect_match(
    lines,
    "number_n1 .*done +[0-9]+ datasets$",
    all = FALSE
  )
  expect_no_match(lines, "\033")
})

test_that("it changes nothing, and finds the project in the working folder", {
  study <- local_study()
  quiet_run(study)
  files <- list.files(project_of(study), recursive = TRUE, full.names = TRUE)
  before <- tools::md5sum(files)
  withr::local_dir(dirname(project_of(study)))
  local_mocked_bindings(window_size = function() c(30, 100))
  # with a terminal it stops by itself when the run is over
  capture.output(watch_progress(project_of(study), once = FALSE))
  expect_identical(tools::md5sum(files), before)
  withr::local_dir(project_of(study))
  expect_identical(read_run()$about$state, "finished")
})

test_that("it follows a run until that is over", {
  states <- c("starting", "running", "finished")
  seen <- 0
  local_mocked_bindings(
    read_run = function(folder) {
      seen <<- seen + 1
      if (seen == 1) {
        return(NULL)
      }
      list(
        about = list(
          state = states[seen - 1],
          started = Sys.time(),
          updated = Sys.time()
        )
      )
    },
    dashboard = function(run, ...) run$about$state,
    window_size = function() c(30, 100)
  )
  expect_message(
    said <- capture.output(watch_progress(seconds = 0.01, once = FALSE)),
    "It waits for a run"
  )
  for (state in states) {
    expect_match(said, state, all = FALSE)
  }
})

test_that("it says so when there is no run, and a half written file is no problem", {
  folder <- withr::local_tempdir()
  expect_error(watch_progress(folder, once = TRUE), "There is no run in")
  expect_error(watch_progress(folder, seconds = 0), "one number above 0")
  dir.create(file.path(folder, "progress"))
  file.create(file.path(folder, "progress", "a.dcf"))
  expect_null(read_run(folder))
  log <- file.path(folder, "progress", "b.log")
  writeLines(c("2026-01-01T10:00:00Z\tdone\tn1\t5\tdatasets", "2026-01-"), log)
  expect_identical(read_events(sub("log$", "dcf", log))$task, "n1")
})

test_that("only the run that wrote last is shown, with all its studies", {
  folder <- withr::local_tempdir()
  dir.create(file.path(folder, "progress"))
  write <- function(study, run, updated) {
    about <- data.frame(
      run,
      mode = "full",
      state = "running",
      started = updated,
      updated
    )
    write.dcf(about, file.path(folder, "progress", paste0(study, ".dcf")))
    event <- paste(updated, "done", study, "5", "datasets", sep = "\t")
    writeLines(event, file.path(folder, "progress", paste0(study, ".log")))
  }
  write("a", "new", "2026-01-02T10:00:00Z")
  write("b", "old", "2026-01-01T10:00:00Z")
  write("c", "new", "2026-01-02T10:00:00Z")
  run <- read_run(folder)
  expect_identical(run$about$run, "new")
  expect_identical(run$events$study, c("a", "c"))
})

test_that("a run of which nothing is back yet can be shown", {
  study <- local_study()
  local_mocked_bindings(create_batches = function(run, needed) {
    lines <<- capture.output(watch_progress(project_of(study), once = TRUE))
    stop("seen")
  })
  lines <- NULL
  expect_error(quiet_run(study, mode = "estimate"), "seen")
  expect_match(lines[2], "not known yet (2 groups not measured)", fixed = TRUE)
  expect_match(
    lines[1],
    "Time left: not known yet (2 tasks not timed)",
    fixed = TRUE
  )
  expect_match(lines, "... and 2 not started yet", fixed = TRUE, all = FALSE)
})
