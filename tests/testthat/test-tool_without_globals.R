## A global variable for as long as a test runs
local_global <- function(name, value, env = parent.frame()) {
  stopifnot(!exists(name, globalenv(), inherits = FALSE))
  assign(name, value, globalenv())
  withr::defer(rm(list = name, envir = globalenv()), envir = env)
}

with_number_line <- function(line) {
  sub("  draw(n)\n", paste0("  ", line, "\n"), fake_code, fixed = TRUE)
}

test_that("a global variable called like a column is no change in the code", {
  code <- with_number_line(
    "dplyr::pull(dplyr::select(data.frame(a_column = draw(n)), a_column))"
  )
  study <- local_study(code = code)
  local({
    local_global("a_column", 0)
    quiet_run(study)
  })
  before <- snapshot(study)
  expect_no_warning(read_results(study)) # it is gone
  expect_identical(quiet_run(study)$status, c("done", "done"))
  local_global("a_column", 5) # it has another value
  expect_no_warning(read_results(study))
  expect_identical(quiet_run(study)$status, c("done", "done"))
  expect_identical(snapshot(study), before)
})

test_that("a variable of the study's file does count, whatever is global", {
  code <- paste0("added <- 1\n", with_number_line("draw(n) + added"))
  study <- local_study(code = code)
  local_global("added", 100)
  quiet_run(study)
  expect_no_warning(read_results(study))
  change_study(study, "added <- 1", "added <- 2")
  expect_warning(read_results(study), "fake/number_n1: added")
  expect_error(quiet_run(study), "fake/number_n1: added")
})

test_that("a study does not find global variables, with and without workers", {
  local_global("only_global", 1)
  for (workers in 0:1) {
    study <- local_study(
      "n = 1",
      "precision_measure = measure_count(1), batch = 1",
      with_number_line("draw(n) + only_global")
    )
    suppressWarnings(quiet_run(study, workers = workers))
    batch <- read_batch(study, "number_n1", 1)
    expect_match(batch$datasets$error, "only_global")
    again <- suppressWarnings(quiet_rerun(
      study,
      "number_n1",
      1,
      workers = workers
    ))
    expect_match(again$datasets$error, "only_global")
  }
})

test_that("a study can attach a package while it runs, and read the random state", {
  lines <- c(
    "library(splines); draw(n) + 0 * length(ns(1:5))",
    "require(splines); draw(n) + 0 * length(ns(1:5))",
    "for (p in 'splines') library(p, character.only = TRUE); draw(n) + 0 * length(ns(1:5))",
    "draw(n) + 0 * length(.Random.seed)"
  )
  for (line in lines) {
    stopifnot(!"package:splines" %in% search())
    study <- local_study(code = with_number_line(line))
    progress <- quiet_run(study)
    if ("package:splines" %in% search()) {
      detach("package:splines")
    }
    expect_identical(progress$status, c("done", "done"))
    expect_identical(progress$failed, c(0L, 0L), ignore_attr = TRUE)
  }
})

test_that("afterwards the functions find global variables again, also after an error", {
  study <- new.env(parent = globalenv())
  fns <- list(
    generate = eval(quote(function() NULL), study),
    analyse = stats::sd,
    method = NULL
  )
  expect_error(run_without_globals(fns, stop("failed")), "failed")
  expect_identical(parent.env(study), globalenv())
  inside <- without_globals(fns, parent.env(study))
  expect_identical(inside, parent.env(globalenv()))
  expect_identical(parent.env(study), globalenv())
  expect_null(study_environment(eval(quote(function() NULL), globalenv())))
})
