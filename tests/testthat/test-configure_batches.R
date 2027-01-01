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
    arguments = arguments,
    row = data.frame(generate = "sample_of"),
    fns = list(generate = function() NULL, method = mean),
    method_name = "mean"
  )
  run$tasks <- list(a = task)
  run$new_batches <- list()
  batches <- batches_of(run, "a", 1:3)
  expect_equal(vapply(batches, `[[`, 1, "number"), c(1, 3))
  expect_equal(batches_of(run, "a", 4)[[1]]$number, 4)
  work <- lapply(batches, `[[`, "work")
  expect_equal(lapply(work, `[[`, "datasets"), list(1:2, 3L))
  seeds <- seed_dataset(3, task, 1:3)
  expect_equal(unlist(lapply(work, `[[`, "seeds")), seeds)
  expect_equal(
    unlist(lapply(work, `[[`, "analysis_seeds")),
    c(
      seed_analysis(seeds[1], task, 1),
      seed_analysis(seeds[2], task, 2),
      seed_analysis(seeds[3], task, 3)
    )
  )
})

## A run whose tasks need what `needed` says, all of one group, with nothing at
## a worker
to_configure <- function(needed, ...) {
  run <- new.env()
  run$seed <- 0
  run$tasks <- sapply(
    names(needed),
    function(id) {
      task <- list(
        group = "g",
        folder = id,
        batch = 2,
        study = "s",
        name = id,
        row = data.frame(generate = id),
        fns = list(generate = function() NULL),
        target = list(measured = TRUE)
      )
      utils::modifyList(task, list(...))
    },
    simplify = FALSE
  )
  run$status <- list(g = list(state = "running"), h = list(state = "running"))
  run$needed <- lapply(needed, function(one) {
    utils::modifyList(list(seconds = 1, over = FALSE), one)
  })
  run$changed <- names(needed)
  run$queue <- run$running <- run$in_batches <- run$new_batches <- list()
  run
}
in_queue <- function(run) {
  lapply(run$queue, function(batch) batch$work$datasets)
}

test_that("a dataset joins the queue once, and a batch is early or not", {
  run <- to_configure(list(a = list(datasets = 1:7, early = 4:7)))
  configure_batches(run)
  # what is early waits for the others
  expect_equal(in_queue(run), list(1:2, 3, 4:5, 6:7))
  expect_identical(run$changed, character())
  configure_batches(run)
  expect_length(run$queue, 4)
  run$changed <- "a"
  run$needed$a$datasets <- 1:8
  configure_batches(run)
  expect_equal(in_queue(run)[[5]], 6:7)
  expect_equal(sort(unlist(in_queue(run))), 1:8)
  # the next round began: nothing is early now, so only the time counts
  run$needed$a$early <- NULL
  expect_false(any(vapply(run$queue, asked_early, NA, run = run)))
})

test_that("batches of a group that is over leave the queue", {
  run <- to_configure(list(
    a = list(datasets = 1:4),
    b = list(datasets = 1:2)
  ))
  configure_batches(run)
  run$needed$a <- list(datasets = NULL, seconds = 1, over = TRUE)
  run$changed <- "a"
  configure_batches(run)
  expect_identical(vapply(run$queue, `[[`, "", "task"), "b")
})

## The order of batches of tasks with these seconds per dataset, as the names of
## the tasks. `group`, `precision` and `at_worker`: of or for which tasks
order_of <- function(
  seconds,
  datasets,
  early = NULL,
  group = rep("g", length(seconds)),
  precision = NULL,
  at_worker = NULL,
  measured = TRUE
) {
  ids <- unique(names(seconds))
  first <- match(ids, names(seconds))
  run <- list(
    queue = Map(
      function(id, n) list(task = id, work = list(datasets = seq_len(n))),
      names(seconds),
      datasets
    ),
    tasks = stats::setNames(
      lapply(group[first], function(one) {
        list(group = one, target = list(measured = measured))
      }),
      ids
    ),
    needed = stats::setNames(
      lapply(first, function(i) {
        all <- seq_len(100)
        list(
          datasets = all,
          early = if (ids[match(i, first)] %in% early) all,
          seconds = seconds[[i]]
        )
      }),
      ids
    ),
    running = lapply(at_worker, function(id) list(task = id)),
    status = sapply(
      unique(group),
      function(one) list(precision = if (one %in% precision) 1),
      simplify = FALSE
    )
  )
  paste(names(sort_queue(run)), collapse = "")
}

test_that("first one batch of each task without a time, then the first datasets, then the rest", {
  # c has no time: one batch of it, and the other one is the longest
  expect_identical(
    order_of(c(a = 1, c = NA, c = NA, d = NA), c(9, 1, 1, 1)),
    "cdca"
  )
  # with a batch of c at a worker there is no reason to hurry with another
  expect_identical(
    order_of(c(c = NA, d = NA), c(1, 1), at_worker = "c"),
    "dc"
  )
  # a group with a precision waits for the one without, also when it is longer
  two <- function(...) {
    order_of(c(a = 60, b = 1), c(9, 1), group = c("g", "h"), ...)
  }
  expect_identical(two(), "ab")
  expect_identical(two(precision = "g"), "ba")
  expect_identical(two(precision = c("g", "h")), "ab")
  # a fixed number of datasets has no first datasets
  expect_identical(two(measured = FALSE), "ab")
})

test_that("the longest batch goes first, and what was asked for early last", {
  expect_identical(
    order_of(c(a = 1, b = 60, c = 2), c(9, 1, 40)),
    "cba"
  )
  expect_identical(order_of(c(a = 5, b = 5), c(2, 2)), "ab") # as it was
  # early waits for the others of its group only
  slow_first <- c(a = 60, b = 1)
  expect_identical(order_of(slow_first, c(1, 1)), "ab")
  expect_identical(order_of(slow_first, c(1, 1), early = "a"), "ba")
  expect_identical(
    order_of(slow_first, c(1, 1), early = "a", group = c("g", "h")),
    "ab"
  )
  expect_identical(order_of(slow_first, c(1, 1), early = c("a", "b")), "ab")
})

test_that("a run gives every task one batch before any task gets its second", {
  study <- local_study(
    "n = c(1, 2, 3)",
    "stop_rule = mcse, target = 100, first_datasets = c(4, 4, 4), batch = 2"
  )
  started <- character()
  real <- start_workers
  local_mocked_bindings(start_workers = function(...) {
    pool <- real(...)
    start <- pool$start
    pool$start <- function(batch) {
      started <<- c(started, batch$task)
      start(batch)
    }
    pool
  })
  quiet_run(study)
  expect_identical(anyDuplicated(started[1:3]), 0L)
  expect_length(started, 6)
})
