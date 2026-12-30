## Does this version give the same results as those in reference/? In before/
## are those of an earlier released version, for the datasets that did not fail.
## In now/ are those since failed datasets are kept. When a test here fails,
## results of studies have changed. If that is on purpose: say so in NEWS and
## make a new reference, see reference/make_reference.R

## Seeds, names and decisions must be identical. Other numbers may differ in
## the last digits: log() and sums are not the same on every kind of computer
expect_as_reference <- function(outcome, folder) {
  expected <- test_path("reference", folder, "expected")
  for (name in names(outcome)) {
    file <- file.path(expected, paste0(name, ".csv"))
    reference <- read_reference(file, like = outcome[[name]])
    label <- paste(folder, name)
    expect_equal(outcome[[name]], reference, tolerance = 1e-10, label = label)
  }
}

## Both: outcome_before() changes the studies, so it comes last
expect_same_results <- function(project, progress) {
  expect_as_reference(outcome_now(project, progress), "now")
  expect_as_reference(outcome_before(project, progress), "before")
}

test_that("a study gives the same results as before", {
  project <- reference_project(test_path("reference"), withr::local_tempdir())
  expect_same_results(project, run_reference(project))
})

test_that("the same tasks are set aside when few datasets may fail", {
  project <- reference_project(test_path("reference"), withr::local_tempdir())
  progress <- suppressWarnings(run_reference(project, max_failed = 1))
  expect_as_reference(list(aside = outcome_aside(progress)), "now")
})

test_that("batches that the earlier version saved are read and continued", {
  project <- reference_project(
    test_path("reference"),
    withr::local_tempdir(),
    saved = TRUE
  )
  files <- list.files(
    file.path(project, "batches"),
    "^batches[.]rds$",
    recursive = TRUE,
    full.names = TRUE
  )
  before <- lapply(files, readRDS)
  # also what runs again of them gives the same, or there is a warning
  expect_no_warning(progress <- run_reference(project))
  after <- lapply(files, readRDS)
  # they are used as they are, not run again: also the time they took is the
  # same
  kept <- Map(function(old, new) new[names(old)], before, after)
  expect_identical(kept, before)
  expect_same_results(project, progress)
})

test_that("a reference says which version made it", {
  made_with <- function(folder) {
    package_version(readLines(test_path("reference", folder, "made_with.txt")))
  }
  expect_length(unlist(made_with("before")), 3) # a released one
  expect_lt(made_with("before"), made_with("now"))
  expect_lte(made_with("now"), packageVersion("SimScheduler"))
})

test_that("NEWS says of a release since which version the results are the same", {
  version <- packageVersion("SimScheduler")
  skip_if(length(unlist(version)) > 3, "not a release")
  news <- readLines(system.file("NEWS.md", package = "SimScheduler"))
  headings <- grep("^# ", news)
  expect_identical(news[headings[1]], paste("# SimScheduler", version))
  of_this_one <- news[seq(headings[1], headings[2])]
  expect_match(
    of_this_one,
    "^[*] .*same results since [0-9.]+[0-9]",
    all = FALSE
  )
})
