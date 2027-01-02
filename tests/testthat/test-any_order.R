## Batches come back in another order in every run. It must not change what a
## study gives: not what it decides, and not its results

## Dataset 3 is odd: the median fails on it, and it alone makes the mean not
## precise enough. So when the mean is back first it asks for more datasets, that
## are not needed in the end: dataset 3 counts for none
not_odd <- "not_odd <- function(results) if (max(results$value) > 5) 0.1 else 0.01"

test_that("a dataset that failed but was not needed does not set a task aside", {
  # the mean fails on five datasets that are not needed
  code <- sub(
    "mean(x),",
    "if (x[1] > 50) stop('no fit') else mean(x),",
    compare_code,
    fixed = TRUE
  )
  code <- sub("median(x) +", "stop_if_odd(x) +", code, fixed = TRUE)
  code <- sub(
    "(n) rnorm(n)",
    "(n, dataset) rnorm(n) + 20 * (dataset == 3) + 99 * (dataset %in% 13:17)",
    code,
    fixed = TRUE
  )
  code <- paste(
    "stop_if_odd <- function(x) if (x[1] > 10) stop('odd') else median(x)",
    code,
    sep = "\n"
  )
  run <- function(back_first) {
    study <- local_compare(
      paste(code, not_odd),
      stopping = "precision_measure = create_measure(not_odd)(0.07), first_datasets = 10, batch = 5"
    )
    progress <- run_in_order(
      study,
      function(batches) which.max(grepl(back_first, batches)),
      max_failed_datasets = 3
    )
    list(progress, length(saved_files(study)))
  }
  one <- run("/mean/")
  other <- run("/the-median/")
  expect_gt(one[[2]], other[[2]]) # some ran that were not needed
  expect_identical(one[[1]]$status, c("done", "done"))
  expect_identical(other[[1]]$status, c("done", "done"))
  expect_identical(one[[1]]$failed, c(0L, 1L))
  expect_identical(other[[1]]$failed, c(0L, 1L))
})

test_that("a method that always fails early does not go on while another is busy", {
  # the mean has its first ten, is not precise enough, and then only fails
  code <- sub(
    "mean(x),",
    "if (attr(x, 'late')) stop('no fit') else mean(x),",
    compare_code,
    fixed = TRUE
  )
  code <- sub(
    "(n) rnorm(n)",
    "(n, dataset) structure(rnorm(n), late = dataset > 10)",
    code,
    fixed = TRUE
  )
  # `last`: the method whose first ten come back after everything else
  run <- function(last) {
    came_back <- 0
    progress <- run_in_order(
      local_compare(code),
      function(batches) {
        came_back <<- came_back + 1
        if (came_back > 40) {
          stop("it goes on without end")
        }
        which.min(grepl(paste0(last, "/batch_00[12]"), batches))
      },
      max_failed_datasets = 3
    )
    list(status = progress$status, came_back = came_back)
  }
  busy <- run("the-median")
  expect_lt(busy$came_back, 15)
  expect_match(busy$status[1], "^set aside: too many datasets failed")
  expect_identical(busy$status[2], "set aside with mean")
  # the same decision in another order, with another number in the message
  expect_match(run("mean")$status[1], "^set aside: too many datasets failed")
})

## Each method fails sometimes, and the first round is not always enough
some_fail <- function() {
  code <- sub(
    "mean(x),",
    "stop_above(mean, 1.2)(x),",
    compare_code,
    fixed = TRUE
  )
  code <- sub(
    "median(x) + rnorm(1, sd = 0.01)",
    "stop_above(median, 1.6)(x) + rnorm(1, sd = 0.01)",
    code,
    fixed = TRUE
  )
  paste(
    "stop_above <- function(fn, most) {
      force(fn)
      function(x) if (x[1] > most) stop('above ', most) else fn(x)
    }",
    code
  )
}
study_with_failures <- function(env = parent.frame()) {
  local_compare(
    some_fail(),
    design = "tasks = data.frame(n = c(4, 5, 9), .target = c(0.1, 0.12, 0.08))",
    stopping = "precision_measure = measure_mcse(0.1), first_datasets = 9, batch = 4",
    env = env
  )
}

## All that a run gives, without how long it took
all_of_it <- function(study, progress) {
  asked <- c("status", "asked_for", "failed", "precision")
  list(
    progress[asked],
    read_results(study),
    saved_table(study),
    read_results(study, drop_failed = TRUE)
  )
}
saved_table <- function(study) {
  read.csv(file.path(project_of(study), "results", "per_dataset", "fake.csv"))
}

test_that("in any order a study decides the same and gives the same results", {
  study <- study_with_failures()
  usual <- all_of_it(study, quiet_run(study, max_failed_datasets = 40))
  expect_identical(unique(usual[[1]]$status), "done")
  expect_gt(sum(usual[[1]]$failed), 10)
  expect_gt(max(usual[[1]]$asked_for), 9)

  ran <- numeric()
  for (seed in 1:8) {
    withr::with_seed(seed, {
      study <- study_with_failures()
      progress <- run_in_order(
        study,
        function(batches) sample(length(batches), 1),
        max_failed_datasets = 40
      )
    })
    expect_identical(all_of_it(study, progress), usual)
    ran <- c(ran, length(saved_files(study)))
  }
  # the runs were not all the same: some ran more that was not needed
  expect_gt(length(unique(ran)), 1)
})

test_that("in any order the same tasks are set aside", {
  max_failed_datasets <- function(most, first) {
    study <- study_with_failures()
    withr::with_seed(1, {
      progress <- run_in_order(study, first, max_failed_datasets = most)
    })
    startsWith(progress$status, "set aside")
  }
  orders <- list(
    function(batches) sample(length(batches), 1),
    function(batches) length(batches),
    function(batches) which.max(grepl("/mean/", batches)),
    function(batches) which.max(grepl("/the-median/", batches))
  )
  for (most in c(2, 5, 8)) {
    aside <- lapply(orders, function(first) max_failed_datasets(most, first))
    expect_length(unique(aside), 1)
  }
})

test_that("real workers give the same results as no workers", {
  study <- study_with_failures()
  usual <- all_of_it(study, quiet_run(study, max_failed_datasets = 40))
  parallel <- study_with_failures()
  progress <- quiet_run(parallel, max_failed_datasets = 40, workers = 2)
  expect_identical(all_of_it(parallel, progress), usual)
})
