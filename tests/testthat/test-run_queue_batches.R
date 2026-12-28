test_that("what is not known yet starts first, and then the longest batch", {
  code <- "
    number <- function(n) { Sys.sleep(n / 1000); as.numeric(Sys.time()) }
    as_it_is <- function(data) list(measured = data.frame(at = data))
  "
  plan <- fake_project("arg_n,target_type,target,batch\n1,count,3,1\n60,count,3,1", code)
  quiet_run(plan)
  results <- read_results(plan)
  expect_equal(results$n[order(results$at)], c(1, 60, 60, 60, 1, 1))
})

test_that("a batch has both seeds of each dataset, those of its own method", {
  task <- list(study = "s", name = "t", folder = "f", batch = 2, arguments = list(method = "mean"))
  run <- list(seed = 3, tasks = list(a = task))
  work <- lapply(batches_of(run, "a", 1:3), `[[`, "work")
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

test_that("free workers get batches, and a lost one goes first until it was lost too often", {
  run <- new.env()
  run$tasks <- list(a = list(datasets = data.frame(seconds = 1)))
  run$status <- list(g = list(state = "running"))
  run$settings <- list(max_lost = 2)
  batch <- function(id) list(id = id, task = "a", group = "g", lost = 0, work = list(datasets = 1))
  run$queue <- list(batch("1"), batch("2"), batch("3"))
  started <- character()
  hand_out(run, list(size = 2, start = function(batch) started <<- c(started, batch$id)))
  expect_identical(started, c("1", "2"))
  expect_named(run$running, c("1", "2"))
  expect_length(run$queue, 1)

  waiting <- function() vapply(run$queue, `[[`, "", "id")
  expect_message(queue_lost(run, run$running[["1"]], "crash"), "1: lost, crash")
  expect_identical(waiting(), c("1", "3"))
  suppressMessages(queue_lost(run, run$queue[[1]], "crash"))
  expect_identical(waiting(), character())
  expect_identical(run$status$g$state, "set aside: a batch was lost 2 times, now: crash")
  # one of a group that is set aside does not run again
  suppressMessages(queue_lost(run, run$running[["2"]], "crash"))
  expect_identical(waiting(), character())
})
