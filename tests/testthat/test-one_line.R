## A run is one line of steps that goes round. Here is what must stay the same,
## however the steps are divided

test_that("rounds that are saved already are all measured before anything runs", {
  rounds <- "precision_measure = measure_own(0.2), first_datasets = 10, batch = 5"
  study <- local_study("n = c(1, 2)", rounds)
  asked_for <- quiet_run(study)$asked_for
  expect_gt(max(asked_for), 10)
  before <- snapshot(study)
  # a run that starts again goes through the same rounds and calculates nothing
  again <- quiet_run(study, budget = 0)
  expect_identical(again$status, c("done", "done"))
  expect_equal(again$asked_for, asked_for)
  expect_identical(snapshot(study), before)
  expect_equal(quiet_run(study, mode = "estimate")$asked_for, asked_for)
})

test_that("a run that stops after any batch goes on to the same results", {
  stopping <- "precision_measure = measure_mcse(0.12), first_datasets = 6, batch = 3"
  whole <- local_compare(stopping = stopping)
  expected <- quiet_run(whole)
  expect_gt(expected$asked_for[1], 6)
  for (batches in c(1, 3, 5)) {
    study <- local_compare(stopping = stopping)
    real <- start_workers
    local({
      local_mocked_bindings(start_workers = function(...) {
        pool <- real(...)
        start <- pool$start
        started <- 0
        pool$start <- function(batch) {
          started <<- started + 1
          if (started > batches) {
            stop("stopped here")
          }
          start(batch)
        }
        pool
      })
      expect_error(quiet_run(study), "stopped here")
    })
    expect_length(saved_files(study), batches)
    progress <- quiet_run(study)
    same <- c("status", "asked_for", "precision")
    expect_equal(progress[same], expected[same])
    expect_equal(read_results(study), read_results(whole))
  }
})

test_that("a run that has spent its budget measures what is back, and starts nothing new", {
  study <- local_study(
    "n = 1",
    "precision_measure = measure_own(0.01), first_datasets = 4, batch = 4",
    with_number("Sys.sleep(0.02)")
  )
  # enough for the first round, and not for what it then needs
  progress <- quiet_run(study, budget = 1 / 3600)
  expect_identical(progress$status, "stopped")
  expect_length(saved_files(study), 1)
  expect_gt(progress$asked_for, 4)
  expect_false(is.na(progress$precision))
})

test_that("only the step that owns a list writes it", {
  owners <- list(
    tasks = c(
      "list_tasks",
      "partial_new",
      "add_datasets",
      "begin_round",
      "ask_early",
      "finish",
      "set_aside"
    ),
    # for datasets that run again nothing is tracked: what was asked is needed
    needed = c("what_is_needed", "partial_new"),
    to_measure = c("track_tasks", "ask_to_measure"),
    # run empties it over the budget, and puts back a batch that was lost
    queue = c("configure_batches", "run_batches", "hand_out", "take_back")
  )
  package <- asNamespace("SimScheduler")
  functions <- Filter(is.function, as.list(package, all.names = TRUE))
  ## The functions that assign to run$<name>, or to a part of it
  writers <- function(name) {
    list <- paste0("^run[$]", name, "($|[[$])")
    assigns <- function(code) {
      if (!is.call(code)) {
        return(FALSE)
      }
      if (identical(code[[1]], as.name("<-"))) {
        if (grepl(list, paste(deparse(code[[2]]), collapse = ""))) {
          return(TRUE)
        }
      }
      # x[, 1] has an empty part
      parts <- Filter(
        function(part) !identical(part, quote(expr = )),
        as.list(code)
      )
      any(vapply(parts, assigns, NA))
    }
    names(Filter(function(fn) assigns(body(fn)), functions))
  }
  for (name in names(owners)) {
    expect_setequal(setdiff(writers(name), "initialise_lists"), owners[[name]])
  }
})

test_that("trying a saved dataset again does not change what a run gives", {
  for (workers in c(0, 2)) {
    runs <- lapply(c(TRUE, FALSE), function(again) {
      study <- local_compare()
      quiet_run(study)
      change_study(study, "measure_mcse(0.1)", "measure_mcse(0.08)")
      if (!again) {
        local_mocked_bindings(repeat_saved = function(run) NULL)
      }
      progress <- quiet_run(study, workers = workers)
      seeds <- lapply(saved_batches(study), function(batch) {
        batch$datasets[c("dataset", "seed", "error", "warning")]
      })
      list(
        progress = progress[c("status", "asked_for", "precision")],
        results = read_results(study),
        fields = unique(unname(lapply(saved_batches(study), names))),
        # on workers, how many ran early depends on the time
        seeds = if (workers == 0) seeds
      )
    })
    expect_identical(runs[[1]], runs[[2]])
    expect_identical(
      runs[[1]]$fields,
      list(c(
        "results",
        "measured",
        "datasets",
        "master_seed",
        "seeds_made_with"
      ))
    )
  }
})

test_that("a small run finds a study that does not give the same results again", {
  expect_no_error(quiet_run(local_study(), mode = "smoke"))
  counted <- file_for_code()
  cat("", file = counted)
  code <- with_number(sprintf(
    "cat('x', file = '%s', append = TRUE); return(file.size('%s'))",
    counted,
    counted
  ))
  expect_error(
    suppressWarnings(quiet_run(local_study(code = code), mode = "smoke")),
    "found a problem"
  )
})
