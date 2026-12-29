test_that("the least precise quantity decides, and only what is not precise enough needs more", {
  now <- data.frame(
    precision = c(1, 3, 2.1),
    target = c(2, 2, 1),
    needed = c(99, 14, 12)
  )
  expect_identical(
    least_precise(now, "own"),
    list(precision = 2.1, target = 1, needed = 14)
  )
  expect_identical(
    least_precise(now[1, ], "own"),
    list(precision = 1, target = 2, needed = 0)
  )
})

test_that("a target function that fails or gives something unusable never counts as done", {
  good <- data.frame(precision = 1, target = 2, needed = 3)
  for (wrong in list(
    NULL,
    NA_real_,
    "0.1",
    good[0, ],
    good[c("precision", "target")],
    transform(good, needed = NA_real_),
    transform(good, precision = "1"),
    transform(good, target = 0)
  )) {
    expect_error(
      least_precise(wrong, "own"),
      "own() gave no usable precision",
      fixed = TRUE
    )
  }
  code <- paste(fake_code, "\nmcse <- function(results, target) stop('oops')")
  expect_identical(
    quiet_run(local_study(code = code))$status,
    rep("set aside: oops", 2)
  )
})

test_that("the package measures the MCSE of every mean itself", {
  code <- "
    number <- function(n) rnorm(2, sd = c(1, 3))
    as_it_is <- function(data) {
      list(
        measured = data.frame(which = c('a', 'b'), value = data, right = TRUE),
        other = data.frame(noise = rnorm(2, sd = 100))
      )
    }"
  plan <- local_study(
    "arg_n,target_type,target,first,batch\n1,mcse,0.5,10,5",
    code
  )
  progress <- quiet_run(plan)
  results <- read_results(plan)
  sds <- tapply(results$value, results$which, sd)
  # b's, and not the noise
  expect_equal(progress$precision, max(sds) / sqrt(progress$asked_for))
  expect_lte(progress$precision, 0.5)
})

test_that("tasks measured together are measured on all their rows and extended together", {
  code <- paste(
    fake_code,
    "
    together <- function(results, target) {
      stopifnot(setequal(results$n, c(1, 2)), setequal(results$task, c('number_n1', 'number_n2')))
      # the first is precise enough already, so what it needs does not count
      data.frame(precision = c(0, 10 / nrow(results)), target = target / 2, needed = c(99, 14))
    }"
  )
  plan <- local_study(
    "arg_n,target_type,target,first,batch,measured_together\n1,together,1,4,2,slope\n2,together,1,6,3,slope",
    code
  )
  progress <- quiet_run(plan)
  expect_identical(progress$status, c("done", "done"))
  expect_equal(progress$asked_for, c(14, 15)) # each 14, in whole batches
})

## The status of a run whose target function starts with this code. `spread` is
## in `other`, and `limit` is both there and an object of the study
status_with <- function(code, before = "") {
  study <- paste0(
    "
    limit <- 3
    number <- function(n) rnorm(1)
    as_it_is <- function(data) {
      list(
        measured = data.frame(value = data),
        other = data.frame(spread = 1, sd = 2, limit = 4, value_of_other = 5)
      )
    }",
    before,
    "\nmcse <- function(results, target) {",
    code,
    "\n  data.frame(precision = 0, target, needed = nrow(results))\n}"
  )
  plan <- "arg_n,label_part,target_type,first,batch,target\n1,one,mcse,4,2,1"
  quiet_run(local_study(plan, study))$status
}

test_that("a column that is not in `measured` is an error, however it is asked for", {
  for (code in c(
    "results$spread",
    "results[['spread']]",
    "sum(results[results$dataset > 1, ]$spread)",
    "results[, 'spread']",
    "results['spread']",
    "results[1:2, c('value', 'spread'), drop = FALSE]",
    "dplyr::filter(results, value < 10)$spread",
    "dplyr::summarise(results, mean(spread))",
    "dplyr::select(results, spread)",
    "dplyr::group_modify(dplyr::group_by(results, task), ~ data.frame(a = sum(.x$spread)))",
    "sum(dplyr::as_tibble(results)$spread)",
    "with(results, mean(spread))"
  )) {
    expect_match(
      status_with(code),
      "^set aside: .*so not .*`spread`.*put it in `measured`",
      info = code
    )
  }
  expect_match(status_with("results$part"), "so not `part`") # a label
  # base R would give `value`
  expect_match(status_with("results$valu"), "no column `valu`")
})

test_that("another object with the name of such a column is not used instead", {
  expect_match(
    status_with("dplyr::summarise(results, mean(limit))"),
    "also has an object `limit`"
  )
  helper <- "\nhelp_with <- function(results) dplyr::summarise(results, a = sum(limit))"
  expect_match(
    status_with("help_with(results)", helper),
    "also has an object `limit`"
  )
  # its own variable, and a function
  expect_identical(
    status_with("limit <- 1; limit + 1; tapply(results$value, results$n, sd)"),
    "done"
  )
})

test_that("a target function gets `measured`, the task, dataset and arguments", {
  code <- "stopifnot(setequal(names(results), c('value', 'dataset', 'task', 'n')))"
  expect_identical(status_with(code), "done")
  code <- sub(
    "summarise_study",
    "mcse <- function(results, target) {
      stopifnot(setequal(names(results), c('value', 'dataset', 'task', 'n', 'method')))
      data.frame(precision = 0, target, needed = 1)
    }
    summarise_study",
    compare_code
  )
  expect_identical(quiet_run(local_compare(code))$status, c("done", "done"))
})
