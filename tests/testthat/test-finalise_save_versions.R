versions_file <- function(plan) {
  file.path(project_of(plan), "results", "versions", "fake.txt")
}

test_that("a study that is done says with which versions it started, and that stays the same", {
  plan <- fake_project()
  quiet_run(plan, mode = "estimate")
  expect_false(file.exists(versions_file(plan)))
  quiet_run(plan)
  lines <- readLines(versions_file(plan))
  expect_match(lines, paste("^R +", getRversion()), all = FALSE)
  expect_match(lines, paste("^dplyr +", packageVersion("dplyr")), all = FALSE)
  expect_no_match(lines, "Not the same")
  quiet_run(plan)
  expect_identical(readLines(versions_file(plan)), lines)
})

test_that("tasks that started with other versions are named", {
  plan <- fake_project()
  quiet_run(plan)
  # as if the second row was added earlier, with an older dplyr
  file <- file.path(project_of(plan), "batches", "fake", "number_n2", "task.rds")
  saved <- readRDS(file)
  saved$time <- as.POSIXct("2020-01-02 03:04")
  part <- if ("dplyr" %in% names(saved$session$otherPkgs)) "otherPkgs" else "loadedOnly"
  saved$session[[part]]$dplyr$Version <- "0.0.1"
  saveRDS(saved, file)
  quiet_run(plan)
  lines <- readLines(versions_file(plan))
  expect_match(lines, "between 2020-01-02 03:04 and ", all = FALSE)
  apart <- lines[seq(which(lines == "Not the same for all tasks:"), length(lines))]
  older <- which(apart == "dplyr 0.0.1")
  expect_identical(apart[older + 1], "  task number_n2")
  expect_identical(sum(grepl("^dplyr ", apart)), 2L)
  expect_true("  task number_n1" %in% apart)
  expect_no_match(apart, "^R ")
})

test_that("a dry or smoke run leaves nothing in the project", {
  plan <- fake_project()
  quiet_run(plan, mode = "smoke")
  expect_false(dir.exists(file.path(project_of(plan), "results")))
})

test_that("versions that cannot be saved are only a warning", {
  local_mocked_bindings(save_versions = function(...) stop("no space left"))
  plan <- fake_project()
  expect_warning(progress <- quiet_run(plan), "its versions are not saved. no space left")
  expect_identical(progress$status, c("done", "done"))
})

test_that("a package has its commit when that is known, and those of R itself are left out", {
  package <- function(...) list(Version = "1.2", ...)
  session <- list(
    R.version = list(version.string = "R version 4.6.2 (2026-10-29)"),
    running = "an OS",
    platform = "a computer",
    otherPkgs = list(b = package(RemoteSha = strrep("0123456789", 4))),
    loadedOnly = list(A = package(RemoteSha = "1.2"), tools = package(Priority = "base"))
  )
  expect_identical(
    versions_of(session),
    c(R = "4.6.2 (2026-10-29)", system = "an OS, a computer", A = "1.2", b = "1.2 (commit 0123456)")
  )
})

test_that("it names a package that the study uses but that was not loaded yet", {
  session <- list(basePkgs = "base", otherPkgs = list(here = 1), loadedOnly = list(also = 1))
  parts <- c("the code", "package base", "package here", "package also", "package later")
  lines <- not_loaded_in_words(list(list(parts = parts, session = session)))
  expect_match(lines, "without a version: later$", all = FALSE)
  lines <- not_loaded_in_words(list(list(parts = parts[1:4], session = session)))
  expect_no_match(lines, "without a version")
})
