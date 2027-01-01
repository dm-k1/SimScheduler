## A study whose numbers depend on a file, which its code does not show, and
## that has something to run again after its first run
local_continued <- function(..., env = parent.frame()) {
  factor <- file_for_code()
  writeLines("1", factor)
  code <- sub(
    "draw(n)",
    sprintf("draw(n) * as.numeric(readLines('%s'))", factor),
    fake_code,
    fixed = TRUE
  )
  for (change in list(...)) {
    code <- sub(change[1], change[2], code, fixed = TRUE)
  }
  study <- local_study(code = code, env = env)
  quiet_run(study)
  change_study(study, "target = c(0.15, 0.3)", "target = c(0.1, 0.3)")
  list(study = study, factor = factor)
}

## What a run says and warns
told <- function(study, ...) {
  warned <- character()
  said <- testthat::capture_messages(withCallingHandlers(
    run_simulations(study, ..., workers = 0),
    warning = function(w) {
      warned <<- c(warned, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  ))
  list(said = paste(said, collapse = ""), warned = warned)
}

test_that("a study that goes on says that its results are still the same", {
  one <- local_continued()
  before <- saved_batches(one$study)
  # only the first task needs more
  told <- told(one$study, budget = 1)
  expect_match(told$said, "last saved dataset of 1 task runs again")
  expect_match(told$said, "The same results as before for 1 task\\.")
  expect_length(told$warned, 0)
  # what was saved is as it was
  expect_identical(saved_batches(one$study)[names(before)], before)
})

test_that("a change that the code does not show gives a warning, and the run goes on", {
  one <- local_continued()
  results <- suppressWarnings(read_results(one$study)) # not done
  last <- max(results$dataset[results$n == 1])
  before <- saved_batches(one$study)
  writeLines("2", one$factor)
  told <- told(one$study, budget = 1)
  expect_length(told$warned, 1)
  expect_match(told$warned, "1 task does not give the same results")
  expect_match(
    told$warned,
    paste0("fake/number_n1, dataset ", last, ": `value` was")
  )
  expect_no_match(told$said, "same results as before for")
  expect_identical(saved_batches(one$study)[names(before)], before)
  expect_gt(length(saved_files(one$study)), length(before))
})

test_that("nothing runs again when it is turned off or nothing else will run", {
  one <- local_continued()
  writeLines("2", one$factor)
  off <- told(one$study, budget = 0) # nothing new may start
  expect_no_match(off$warned, "results as before")
  expect_no_match(off$said, "runs? again")
  off <- told(one$study, budget = 1, check_saved = FALSE)
  expect_length(off$warned, 0)
  expect_no_match(off$said, "runs? again")
  done <- told(one$study, budget = 1)
  expect_length(done$warned, 0)
  expect_no_match(done$said, "runs? again")
  # nor in a new study
  expect_no_match(told(local_study(), budget = 1)$said, "runs? again")
})

test_that("the last dataset that did not fail runs again", {
  datasets <- data.frame(dataset = c(1, 3, 2), error = c(NA, "no fit", NA))
  expect_equal(last_good_dataset(list(datasets = datasets)), 2)
  expect_identical(last_good_dataset(list(datasets = datasets[2, ])), NA_real_)
  expect_identical(last_good_dataset(list(datasets = datasets[0, ])), NA_real_)
})

test_that("every task that goes on is compared, also on workers and with methods", {
  study <- local_compare()
  quiet_run(study)
  change_study(study, "target = 0.1", "target = 0.08")
  expect_message(
    suppressWarnings(run_simulations(study, workers = 2, budget = 1)),
    "The same results as before for 1 task\\."
  ) |>
    suppressMessages()
})

## A batch with these results, all of dataset 1
batch_with <- function(results, error = NA, measured = "value") {
  list(
    results = cbind(results, dataset = rep(1, nrow(results))),
    measured = measured,
    datasets = data.frame(dataset = 1, error = error)
  )
}

test_that("only what was measured can be different, and in words", {
  compare <- function(before, now, ...) {
    compare_again(list(`1` = batch_with(before)), batch_with(now, ...), 1)
  }
  one <- data.frame(value = c(1, 2), time = 3)
  expect_null(unlist(compare(one, one)))
  expect_null(unlist(compare(one, transform(one, value = value + 1e-12))))
  expect_identical(
    compare(one, transform(one, value = c(1, 2.5)))$measured,
    "`value` was 2 and is now 2.5"
  )
  later <- compare(one, transform(one, time = 4))
  expect_null(later$measured)
  expect_identical(later$other, "time")
  expect_match(compare(one, one[1, ])$measured, "it had 2 rows, and now 1")
  expect_match(compare(one, one["time"])$measured, "`value` is empty now")
  expect_match(
    compare(one, one, error = "no file\nx")$measured,
    "fails now: no file$"
  )

  # empty columns come from other datasets in the batch; a factor became text
  wide <- transform(one, other = NA, name = "a")
  narrow <- transform(one, name = factor("a"))
  expect_null(unlist(compare(wide, narrow)))
  # NA became a number
  gap <- transform(one, value = c(1, NA))
  expect_match(compare(gap, one)$measured, "`value` was NA and is now 2")
})

test_that("a batch that is lost is a warning too, and many tasks fit in it", {
  # each is a row of its own
  tell <- function(found, last) {
    tasks <- lapply(names(last), function(id) list(group = id))
    run <- list(tasks = stats::setNames(tasks, names(last)))
    tell_compared(run, found, last)
  }
  last <- c(`s/a` = 4)
  expect_warning(
    tell(list(`s/a` = list(lost = "a {crash}")), last),
    "could not be run again:.*s/a, dataset 4: a \\{crash\\}"
  )
  many <- stats::setNames(
    rep(list(list(measured = "new")), 14),
    paste0("s/", 1:14)
  )
  last <- stats::setNames(1:14, names(many))
  expect_warning(tell(many, last), "14 tasks do not.*and 4 more")
  expect_message(
    tell(list(`s/a` = list(other = "time")), c(`s/a` = 4)),
    "In `other` this was different: `time`"
  )
})

test_that("a lost worker does not stop the run", {
  one <- local_continued()
  lost <- 0
  real <- start_workers
  local_mocked_bindings(start_workers = function(...) {
    pool <- real(...)
    pool$again <- pool$start
    now <- NULL
    started <- started_new <- FALSE
    next_back <- pool$next_back
    pool$start <- function(batch) {
      now <<- batch$id
      # the first one is the saved dataset
      started_new <<- started
      started <<- TRUE
      pool$again(batch)
    }
    pool$next_back <- function(wait) {
      if (!started_new) {
        lost <<- lost + 1
        return(list(id = now, lost = "it crashed"))
      }
      next_back(wait)
    }
    pool
  })
  told <- told(one$study, budget = 1)
  expect_equal(lost, 1)
  expect_match(told$warned, "could not be run again:.*it crashed")
  expect_match(told$said, "2 of 2 tasks done")
})
