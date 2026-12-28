test_that("a batch that is back waits by the folder of its task, with how its seeds were made", {
  run <- new.env()
  run$seed <- 3
  run$tasks <- list(a = list(folder = "f"))
  keep_result(run, list(task = "a", number = 2), list(results = "r"))
  expected <- list(results = "r", master_seed = 3, seeds_made_with = seeds_made_with)
  expect_identical(run$not_saved, list(f = list(`2` = expected)))
})

test_that("a batch is saved at once, but a file is not written again and again", {
  folder <- withr::local_tempdir()
  run <- new.env()
  back <- function(number) run$not_saved[[folder]][[number]] <- "a batch"
  saved <- function() names(read_batches(folder))
  back("1")
  save_what_is_due(run)
  expect_identical(saved(), "1")
  back("2")
  save_what_is_due(run)
  back("3")
  save_what_is_due(run)
  expect_identical(saved(), "1")
  run$saved[[folder]]$at <- Sys.time() - 6
  save_what_is_due(run)
  expect_identical(saved(), c("1", "2", "3"))
  # a file that took 2 seconds waits longer
  back("4")
  run$saved[[folder]] <- list(at = Sys.time() - 30, took = 2)
  save_what_is_due(run)
  expect_length(saved(), 3)
  save_all(run)
  expect_length(saved(), 4)
  expect_length(run$not_saved, 0)
})

test_that("what is back is saved when a run stops with an error", {
  plan <- fake_project()
  calls <- 0
  original <- take_back
  local_mocked_bindings(take_back = function(run, back) {
    calls <<- calls + 1
    if (calls == 4) {
      stop("stopped here")
    }
    original(run, back)
  })
  expect_error(quiet_run(plan), "stopped here")
  expect_length(saved_files(plan), 3)
})
