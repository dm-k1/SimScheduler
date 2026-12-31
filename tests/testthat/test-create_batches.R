test_that("a batch has a number that is free, and both seeds of each dataset, for its method", {
  run <- new.env()
  run$seed <- 3
  arguments <- list(method = "mean")
  task <- list(
    study = "s",
    name = "t",
    folder = "f",
    batch = 2,
    batches = 2,
    arguments = arguments
  )
  run$tasks <- list(a = task)
  run$new_batches <- list()
  batches <- batches_of(run, "a", 1:3)
  expect_equal(vapply(batches, `[[`, 1, "number"), c(1, 3))
  expect_equal(batches_of(run, "a", 4)[[1]]$number, 4)
  work <- lapply(batches, `[[`, "work")
  expect_equal(lapply(work, `[[`, "datasets"), list(1:2, 3L))
  seeds <- dataset_seeds(3, "s", "t", 1:3)
  expect_equal(unlist(lapply(work, `[[`, "seeds")), seeds)
  expect_equal(
    unlist(lapply(work, `[[`, "analysis_seeds")),
    c(
      analysis_seeds(seeds[1], "mean", 1),
      analysis_seeds(seeds[2], "mean", 2),
      analysis_seeds(seeds[3], "mean", 3)
    )
  )
})

## A run with one task in batches of one dataset, and two workers that give back
## what `back` says
two_workers <- function(back) {
  run <- new.env()
  run$seed <- 0
  run$settings <- list(max_lost = 2, budget = 1)
  run$tasks <- list(
    a = list(group = "g", folder = "f", batch = 1, study = "s", name = "a")
  )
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
needs <- function(datasets, over = FALSE, hours = 0, this_round = NULL) {
  one <- list(
    datasets = datasets,
    this_round = this_round,
    seconds = 1,
    over = over
  )
  list(tasks = list(a = one), hours = hours)
}
nothing <- list(tasks = list(), hours = 0)

test_that("the others go on while a batch is on its way, and a result is given back at once", {
  run <- two_workers(function(wait) NULL)
  expect_identical(
    create_batches(run, needs(1:3)),
    list(on_their_way = "a", idle = FALSE)
  )
  expect_identical(run$started, c("batch_001", "batch_002"))
  run$pool$next_back <- function(wait) {
    list(id = "f/batch_002", result = "results")
  }
  given <- create_batches(run, nothing)
  expect_identical(given$result, "results")
  expect_identical(given$batch$number, 2L)
  expect_named(run$running, "f/batch_001")
  # what a worker has already does not join the queue again
  run$pool$next_back <- function(wait) NULL
  create_batches(run, needs(c(1, 3)))
  expect_length(run$started, 3)
  expect_length(run$queue, 0)
})

test_that("a lost batch goes first, until it was lost too often", {
  run <- two_workers(function(wait) list(id = "f/batch_001", lost = "crash"))
  expect_message(create_batches(run, needs(1:4)), "batch_001: lost, crash")
  expect_equal(vapply(run$queue, `[[`, 1L, "number"), c(1, 3, 4))
  given <- suppressMessages(create_batches(run, nothing))
  expect_identical(
    given$gave_up,
    list(
      group = "g",
      task = "a",
      reason = "a batch was lost 2 times, now: crash"
    )
  )
  # one of a group that is over does not run again, and what waits leaves the
  # queue
  run$pool$next_back <- function(wait) list(id = "f/batch_002", lost = "crash")
  suppressMessages(given <- create_batches(run, needs(NULL, over = TRUE)))
  expect_length(run$queue, 0)
  expect_null(given$gave_up)
  expect_identical(create_batches(run, nothing), list(idle = TRUE))
})

test_that("over the budget nothing new starts, and what was asked for early is not waited for", {
  run <- two_workers(function(wait) NULL)
  create_batches(run, needs(1:4))
  expect_identical(
    create_batches(run, needs(5:6, this_round = 9))$on_their_way,
    character()
  )
  create_batches(run, needs(1:4, hours = 2))
  expect_length(run$queue, 0)
  expect_length(run$started, 2)
  # also when there is room again
  create_batches(run, needs(7))
  expect_length(run$queue, 0)
})

test_that("what is not known yet starts first, and then the longest batch", {
  # batches of tasks that take these seconds per dataset
  starts <- function(seconds, datasets, early = NULL) {
    names(seconds) <- letters[seq_along(seconds)]
    run <- list(
      queue = Map(
        function(task, n) list(task = task, work = list(datasets = seq_len(n))),
        names(seconds),
        datasets
      ),
      tasks = lapply(seconds, function(one) list(group = "g")),
      needed = lapply(seconds, function(one) list(seconds = one))
    )
    for (task in early) {
      run$needed[[task]]$this_round <- 99
    }
    names(first_to_start(run))
  }
  expect_identical(starts(c(1, NA, 60), c(9, 1, 1)), "b")
  expect_identical(starts(c(1, 60, 2), c(9, 1, 40)), "c")
  expect_identical(starts(c(5, 5), c(2, 2)), "a") # the first in the queue
  # what was asked for early waits for the others of its group
  expect_identical(starts(c(60, 1), c(1, 1), early = "a"), "b")
  expect_identical(starts(c(60, 1), c(1, 1), early = c("a", "b")), "a")
})
