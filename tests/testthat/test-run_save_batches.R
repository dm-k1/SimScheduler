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

test_that("a study with a file per batch, of an older version, goes on with the same results", {
  plan <- fake_project()
  quiet_run(plan, mode = "estimate")
  root <- file.path(project_of(plan), "batches", "fake")
  for (folder in file.path(root, c("number_n1", "number_n2"))) {
    batches <- read_batches(folder)
    for (number in names(batches)) {
      saveRDS(batches[[number]], file.path(folder, sprintf("batch_%03d.rds", as.integer(number))))
    }
    unlink(batches_file(folder))
  }
  older <- list.files(root, "^batch_", recursive = TRUE, full.names = TRUE)
  before <- tools::md5sum(older)
  quiet_run(plan)
  expect_true(file.exists(batches_file(file.path(root, "number_n1"))))
  expect_identical(tools::md5sum(older), before)
  whole <- fake_project()
  quiet_run(whole)
  expect_identical(read_results(plan), read_results(whole))
  expect_identical(saved_files(plan), saved_files(whole))
})
