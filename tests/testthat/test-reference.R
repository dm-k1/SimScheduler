## Does this version give the same results as the one in made_with.txt? When a
## test here fails, results of studies have changed. If that is on purpose: say
## so in NEWS and make the reference again, see reference/make_reference.R

## Seeds, names and decisions must be identical. Other numbers may differ in
## the last digits: log() and sums are not the same on every kind of computer
expect_as_reference <- function(outcome, study) {
  for (name in names(outcome)) {
    file <- test_path("reference", study, "expected", paste0(name, ".csv"))
    expected <- read_reference(file, like = outcome[[name]])
    label <- paste0(study, ": ", name)
    expect_equal(outcome[[name]], expected, tolerance = 1e-10, label = label)
    # a large whole number, such as a seed, can be off by one within that
    whole <- vapply(expected, is.integer, NA)
    expect_identical(outcome[[name]][whole], expected[whole], label = label)
  }
}

local_reference <- function(study, saved = FALSE, env = parent.frame()) {
  project <- withr::local_tempdir(.local_envir = env)
  reference_study(test_path("reference"), study, project, saved)
}

for (study in reference_studies(test_path("reference"))) {
  test_that(paste(study, "gives the same results as before"), {
    file <- local_reference(study)
    outcome <- reference_outcome(file, run_reference(file))
    expect_as_reference(outcome, study)
    # also no table too few
    tables <- list.files(test_path("reference", study, "expected"))
    expect_setequal(tables, paste0(c(names(outcome), "set_aside"), ".csv"))
  })

  # the workers use the installed package
  test_that(paste(study, "gives the same results with workers"), {
    file <- local_reference(study)
    outcome <- reference_outcome(file, run_reference(file, workers = 2))
    expect_as_reference(outcome, study)
  })

  test_that(paste(study, "has the same tasks set aside"), {
    file <- local_reference(study)
    progress <- suppressWarnings(run_reference(file, max_failed_datasets = 1))
    outcome <- list(set_aside = reference_set_aside(progress))
    expect_as_reference(outcome, study)
  })

  test_that(paste(study, "goes on with batches that were saved before"), {
    file <- local_reference(study, saved = TRUE)
    before <- reference_batches(file)
    # also what runs again of them gives the same, or there is a warning
    expect_no_warning(progress <- run_reference(file))
    # they are used and not run again: also the time they took is the same
    after <- reference_batches(file)[names(before)]
    kept <- Map(function(old, new) new[names(old)], before, after)
    expect_identical(kept, before)
    expect_as_reference(reference_outcome(file, progress), study)
  })
}
