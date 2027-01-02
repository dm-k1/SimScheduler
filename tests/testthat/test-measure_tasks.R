test_that("the least precise quantity decides, and only what is not precise enough needs more", {
  now <- data.frame(
    precision = c(1, 3, 2.1),
    target = c(2, 2, 1)
  )
  expect_identical(
    least_precise(now, c(99, 14, 12)),
    list(precision = 2.1, target = 1, needed = 14)
  )
  expect_identical(
    least_precise(now[1, ], 99),
    list(precision = 1, target = 2, needed = 0)
  )
})

test_that("a stopping rule gives numbers, or a table with a target for each", {
  now <- function(x) as_precision(x, target = 5, "own")
  expect_identical(now(3), data.frame(precision = 3, target = 5))
  expect_identical(
    now(c(a = 3, b = 4)),
    data.frame(precision = 3:4 + 0, target = 5)
  )
  both <- data.frame(precision = c(1, 2), target = c(3, 4))
  expect_identical(now(both), both)
  expect_identical(now(both["precision"])$target, c(5, 5))
})

test_that("a stopping rule that fails or gives something unusable never counts as done", {
  good <- data.frame(precision = 1, target = 2)
  for (wrong in list(
    NULL,
    NA_real_,
    numeric(),
    "0.1",
    good[0, ],
    good["target"],
    transform(good, precision = "1"),
    transform(good, target = NA_real_),
    transform(good, target = 0)
  )) {
    expect_error(
      as_precision(wrong, 1, "own"),
      "own() gave no usable precision",
      fixed = TRUE
    )
  }
  expect_error(as_precision(cbind(good, needed = 3), 1, "own"), "`needed`")
  code <- paste(fake_code, "\nmcse <- function(results) stop('oops')")
  expect_identical(
    quiet_run(local_study(code = code))$status,
    rep("set aside: oops", 2)
  )
})

test_that("the datasets that are needed are calculated for each quantity apart", {
  now <- data.frame(precision = c(2, 4), target = c(1, 2))
  one <- function(mcse_now, mcse_target, datasets_now) {
    if (mcse_now == 2) mcse_target + datasets_now else 0
  }
  expect_identical(needed_for(now, 10, one), c(11, 0))
  expect_identical(needed_for(now, 10, needed_for_mcse), c(40, 40))
  for (wrong in list(NULL, NA_real_, "5", 1:2)) {
    expect_error(needed_for(now, 10, function(...) wrong), "no usable number")
  }
})

test_that("a rule with an argument `target` gets it, and can give each method its own", {
  code <- paste(
    compare_code,
    "
    per_method <- function(results, target) {
      stopifnot(target == 0.5)
      strict <- results$method[1] == 'mean'
      data.frame(
        precision = 1 / nrow(results),
        target = if (strict) target / 10 else target
      )
    }"
  )
  study <- local_compare(
    code,
    stopping = "precision_measure = create_measure(per_method)(0.5), first_datasets = 5, batch = 1"
  )
  progress <- quiet_run(study)
  # 1 / 5 is 4 times 0.05: 16 times as many datasets
  expect_equal(progress$asked_for, c(80, 80))
  expect_equal(progress$target, c(0.05, 0.05))
})

test_that("the datasets are counted, and not the rows", {
  code <- "
    number <- function(n) rnorm(1)
    as_it_is <- function(data) list(measured = data.frame(part = 1:3, value = data))
    fixed <- function(results) if (nrow(results) == 12) 2 else 0"
  study <- local_study(
    "n = 1",
    "precision_measure = create_measure(fixed)(1), first_datasets = 4, batch = 1",
    code
  )
  expect_equal(quiet_run(study)$asked_for, 16)
})

test_that("the package measures the MCSE of one column, and of nothing else", {
  with_measured <- function(measured) {
    code <- paste0(
      "
      number <- function(n) rnorm(2, sd = 3)
      as_it_is <- function(data) {
        list(
          measured = data.frame(",
      measured,
      "),
          other = data.frame(noise = 100 * data[1])
        )
      }"
    )
    study <- local_study(
      "n = 1",
      "precision_measure = measure_mcse(0.9), first_datasets = 10, batch = 5",
      code
    )
    list(
      progress = quiet_run(study),
      # it warns when the precision could not be measured
      results = suppressWarnings(read_results(study))
    )
  }
  one <- with_measured("value = data[1]")
  expect_equal(
    one$progress$precision,
    sd(one$results$value) / sqrt(one$progress$asked_for)
  )
  expect_lte(one$progress$precision, 0.9)
  status <- with_measured("a = data[1], b = data[2]")$progress$status
  expect_match(status, "one column.*`a` and `b`.*create_measure")
  expect_match(
    with_measured("value = data[1], which = 'a'")$progress$status,
    "one column"
  )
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
    "\nmcse <- function(results) {",
    code,
    "\n  0\n}"
  )
  quiet_run(local_study(
    "n = 1, .label_part = 'one'",
    "precision_measure = measure_own(1), first_datasets = 4, batch = 2",
    study
  ))$status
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
    "dplyr::group_modify(dplyr::group_by(results, setting), ~ data.frame(a = sum(.x$spread)))",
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

test_that("a target function gets `measured`, the setting, dataset and arguments", {
  code <- "stopifnot(setequal(names(results), c('value', 'dataset', 'setting', 'n')))"
  expect_identical(status_with(code), "done")
  code <- sub(
    "summarise_study",
    "mcse <- function(results) {
      stopifnot(setequal(names(results), c('value', 'dataset', 'setting', 'n', 'method')))
      0
    }
    summarise_study",
    compare_code
  )
  study <- local_compare(
    code,
    stopping = "precision_measure = measure_own(1), first_datasets = 5"
  )
  expect_identical(quiet_run(study)$status, c("done", "done"))
})
