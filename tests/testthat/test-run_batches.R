## A run with one task in batches of one dataset, and two workers that give back
## what `back` says
two_workers <- function(back) {
  run <- new.env()
  run$seed <- 0
  run$settings <- list(max_lost = 2, budget = 1)
  run$tasks <- list(
    a = list(
      group = "g",
      folder = "f",
      batch = 1,
      study = "s",
      name = "a",
      target = list(measured = FALSE)
    )
  )
  run$hours <- 0
  run$to_measure <- list()
  run$queue <- run$running <- run$in_batches <- run$new_batches <- list()
  run$over_budget <- FALSE
  run$started <- character()
  run$reported <- Sys.time()
  run$pool <- list(
    size = 2,
    start = function(batch) run$started <- c(run$started, basename(batch$id)),
    next_back = back
  )
  run
}
## One time round: this is needed, and it goes to the workers
go_round <- function(run, datasets, over = FALSE, hours = 0, early = NULL) {
  run$needed$a <- list(
    datasets = datasets,
    early = early,
    seconds = 1,
    over = over
  )
  run$changed <- "a"
  run$hours <- hours
  configure_batches(run)
  run_batches(run)
}

test_that("the others go on while a batch is on its way, and a result is given back at once", {
  run <- two_workers(function(wait) NULL)
  expect_identical(
    go_round(run, 1:3),
    list(on_their_way = "a", idle = FALSE)
  )
  expect_identical(run$started, c("batch_001", "batch_002"))
  run$pool$next_back <- function(wait) {
    list(id = "f/batch_002", result = "results")
  }
  given <- run_batches(run)
  expect_identical(given$result, "results")
  expect_identical(given$batch$number, 2L)
  expect_named(run$running, "f/batch_001")
  # what a worker has already does not join the queue again
  run$pool$next_back <- function(wait) NULL
  go_round(run, c(1, 3))
  expect_length(run$started, 3)
  expect_length(run$queue, 0)
})

test_that("a lost batch goes first, until it was lost too often", {
  run <- two_workers(function(wait) list(id = "f/batch_001", lost = "crash"))
  expect_message(go_round(run, 1:4), "batch_001: lost, crash")
  expect_equal(vapply(run$queue, `[[`, 1L, "number"), c(1, 3, 4))
  given <- suppressMessages(run_batches(run))
  expect_identical(
    given$gave_up[c("group", "task", "reason", "lost")],
    list(
      group = "g",
      task = "a",
      reason = "a batch was lost 2 times, now: crash",
      lost = "crash"
    )
  )
  expect_identical(given$gave_up$batch$number, 1L)
  # one of a group that is over does not run again, and what waits leaves the
  # queue
  run$pool$next_back <- function(wait) list(id = "f/batch_002", lost = "crash")
  suppressMessages(given <- go_round(run, NULL, over = TRUE))
  expect_length(run$queue, 0)
  expect_null(given$gave_up)
  expect_identical(run_batches(run), list(idle = TRUE))
})

test_that("over the budget nothing new starts, and what was asked for early is not waited for", {
  run <- two_workers(function(wait) NULL)
  go_round(run, 1:4)
  expect_identical(
    go_round(run, 1:6, early = 1:6)$on_their_way,
    character()
  )
  go_round(run, 1:4, hours = 2)
  expect_length(run$queue, 0)
  expect_length(run$started, 2)
  # also when there is room again
  go_round(run, 7)
  expect_length(run$queue, 0)
})

test_that("nothing starts while something is left to measure", {
  run <- two_workers(function(wait) stop("waits"))
  run$to_measure <- list(g = list(ids = "a", early = FALSE))
  # it can turn out to be over the budget, or not any more
  expect_identical(
    go_round(run, 1:3, hours = 2),
    list(on_their_way = "a", idle = FALSE)
  )
  expect_length(run$started, 0)
  expect_length(run$queue, 3)
  expect_false(run$over_budget)
})
