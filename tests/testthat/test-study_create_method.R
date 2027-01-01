settings_code <- "
shift <- function(x, by, times = 1) mean(x) * times + by
make <- function(n, beta) rnorm(n, beta)
centre <- function(data, method) {
  list(
    measured = data.frame(value = method(data)),
    other = data.frame(first = data[1])
  )
}
"
two_methods <- "list(
  moved = create_method(shift, by = c(0, 10), times = c(1, 2)),
  plain = function(x) mean(x)
)"
local_settings <- function(
  methods = two_methods,
  code = settings_code,
  design = "n = 5, beta = c(0, 1)",
  smoke = "list()",
  env = parent.frame()
) {
  local_study(
    design,
    "datasets_needed = 4, batch = 2",
    code,
    generate = "make",
    analyse = "centre",
    methods = methods,
    smoke = smoke,
    env = env
  )
}
all_names <- c(
  "moved_by0_times1",
  "moved_by0_times2",
  "moved_by10_times1",
  "moved_by10_times2",
  "plain"
)

test_that("every combination is a method on the same data, with its settings in the results", {
  study <- local_settings()
  progress <- quiet_run(study)
  expect_identical(progress$method, rep(all_names, 2))
  results <- read_results(study)
  expect_equal(nrow(results), 2 * 5 * 4)

  one <- results[results$dataset == 2 & results$beta == 1, ]
  expect_identical(one$method, all_names)
  expect_equal(one$by, c(0, 0, 10, 10, NA))
  expect_equal(one$times, c(1, 2, 1, 2, NA))
  expect_length(unique(one$first), 1)
  plain <- one$value[5]
  expect_equal(
    one$value,
    c(plain, 2 * plain, plain + 10, 2 * plain + 10, plain)
  )

  file <- file.path(project_of(study), "results", "per_dataset", "fake.csv")
  expect_true(all(c("method", "by", "times") %in% names(read.csv(file))))
})

test_that("a setting works with workers, and when datasets run again", {
  study <- local_settings()
  quiet_run(study, workers = 1)
  results <- read_results(study)
  one <- quiet_rerun(study, "make_n5_beta1", 3, method = "moved_by10_times2")
  same <- results$task == "make_n5_beta1" &
    results$dataset == 3 &
    results$method == "moved_by10_times2"
  expect_equal(one$results$value, results$value[same])
  batch <- read_batch(study, "make_n5_beta1", 1, "moved_by10_times2")
  again <- quiet_rerun(
    study,
    "make_n5_beta1",
    batch$datasets$dataset,
    "moved_by10_times2"
  )
  expect_identical(again$results$value, batch$results$value)
  expect_identical(
    again$compared$compared,
    rep("the same", nrow(batch$datasets))
  )
  # the settings are columns, as in the results
  expect_named(again$results, names(results))
})

test_that("new values and methods leave the saved batches of the others", {
  study <- local_settings()
  quiet_run(study)
  before <- snapshot(study)
  # also with another method first, that has a new setting
  change_study(
    study,
    "  moved = create_method(shift, by = c(0, 10)",
    "  half = create_method(function(x, a) mean(x) * a, a = 0.5),
  moved = create_method(shift, by = c(0, 10, 20)"
  )
  progress <- quiet_run(study)
  expect_identical(
    progress$method[1:7],
    c("half_a0.5", all_names[1:4], "moved_by20_times1", "moved_by20_times2")
  )
  expect_identical(snapshot(study)[names(before)], before)

  # a change in one function is only about its own methods
  change_study(study, "mean(x) * times + by", "mean(x) * times - by")
  error <- conditionMessage(tryCatch(quiet_run(study), error = identity))
  expect_equal(sum(grepl("^[*] fake/", strsplit(error, "\n")[[1]])), 12)
  expect_no_match(error, "plain|half")
})

test_that("a list of functions keeps its names, arguments and seeds", {
  as_functions <- local_settings("list(plain = function(x) mean(x))")
  with_others <- local_settings()
  quiet_run(as_functions)
  quiet_run(with_others)
  one <- read_batch(as_functions, "make_n5_beta0", 1, "plain")
  other <- read_batch(with_others, "make_n5_beta0", 1, "plain")
  expect_identical(one$results, other$results)
  expect_identical(
    read_study(with_others)$arguments[["make_n5_beta0/plain"]],
    list(n = 5, beta = 0, method = "plain")
  )
})

test_that("an NA is not passed, and is not in the name", {
  study <- local_settings(
    "list(moved = create_method(shift, by = 1, times = c(NA, 3)))"
  )
  expect_identical(
    unique(quiet_run(study)$method),
    c("moved_by1", "moved_by1_times3")
  )
  results <- read_results(study)
  by <- split(results$value, results$method)
  expect_equal(3 * (by$moved_by1 - 1), by$moved_by1_times3 - 1)
})

test_that("a smoke test can try some of the combinations", {
  study <- local_settings(
    code = paste0(
      settings_code,
      "summarise_study <- function(results) aggregate(value ~ method, results, mean)"
    ),
    smoke = "list(methods = c('plain', 'moved_by10_times2'))"
  )
  progress <- suppressMessages(
    run_simulations(study, workers = 0, budget = 1, mode = "smoke")
  )
  expect_setequal(progress$method, c("plain", "moved_by10_times2"))
  expect_equal(progress$failed, rep(0, 4))
})

test_that("two items can have the same name, to leave a combination out", {
  first <- "moved = create_method(shift, by = c(0, 10), times = c(1, 2))"
  study <- local_settings(paste0("list(", first, ")"))
  quiet_run(study)
  before <- snapshot(study)
  change_study(
    study,
    first,
    "moved = create_method(shift, by = 0, times = c(1, 2)),
  moved = create_method(shift, by = 10, times = 1)"
  )
  progress <- quiet_run(study)
  expect_identical(unique(progress$method), all_names[1:3])
  expect_identical(snapshot(study), before)
  results <- read_results(study)
  by <- split(results$value, results$method)
  expect_equal(by$moved_by10_times1, by$moved_by0_times1 + 10)
})

test_that("a repair for one setting can leave the batches of the others", {
  study <- local_settings(
    "list(moved = create_method(shift, by = c(0, 10)))",
    sub(
      "mean(x)",
      "if (by == 10) stop('typo') else mean(x)",
      settings_code,
      fixed = TRUE
    )
  )
  quiet_run(study, max_failed = 1)
  before <- snapshot(study)
  change_study(study, "stop('typo')", "mean(x) + 10")
  expect_error(quiet_run(study), "moved_by0: method")
  folders <- list.dirs(file.path(project_of(study), "batches"))
  unlink(folders[basename(folders) == "moved_by10"], recursive = TRUE)
  expect_identical(quiet_run(study, accept = "method")$status, rep("done", 4))
  # what is saved of the code does change
  kept <- grep("moved_by0/batch", names(before), value = TRUE)
  expect_length(kept, 2)
  expect_identical(snapshot(study)[kept], before[kept])
})

test_that("settings that do not fit the study are refused", {
  refused <- function(why, ...) {
    said <- expect_error(read_study(local_settings(...)), "cannot be read")
    expect_match(conditionMessage(said$parent), why)
  }
  refused("cannot be called `n`", "list(a = create_method(rnorm, n = 1))")
  refused(
    "cannot be called `dataset`",
    "list(a = create_method(function(x, dataset) x, dataset = 1))"
  )
  refused(
    "cannot be called `method`",
    "list(a = create_method(function(x, method) x, method = 'b'))"
  )
  for (part in c(
    "make <- function(n, beta",
    "centre <- function(data, method"
  )) {
    refused(
      "has an argument `by`, but that is a setting",
      code = sub(part, paste0(part, ", by = 1"), settings_code, fixed = TRUE)
    )
  }
  refused("made by `create_method\\(\\)`", "create_method(shift, by = 1)")
  refused("made by `create_method\\(\\)`", "list(create_method(shift, by = 1))")
  refused(
    "same name: \"a_by1\"",
    "list(a = create_method(shift, by = c(1, 1)))"
  )
  refused(
    "same name",
    "list(a_by1 = mean, a = create_method(shift, by = 1))"
  )
  refused(
    "`by` is text in one method",
    "list(a = create_method(shift, by = 1), b = create_method(shift, by = 'x'))"
  )
})

test_that("generate with `...` does not see the settings", {
  code <- sub(
    "function(n, beta)",
    "function(n, beta, ...) if (...length() > 0) stop('sees it') else",
    settings_code,
    fixed = TRUE
  )
  expect_equal(quiet_run(local_settings(code = code))$failed, rep(0, 10))
})

test_that("create_method() checks its settings", {
  fit <- function(data, scale, ...) data
  expect_error(create_method("fit"), "must be a function")
  expect_error(create_method(), "must be a function")
  expect_error(create_method(fit, 1), "needs a name")
  expect_error(create_method(fit, scale = 1, scale = 2), "given twice")
  expect_error(create_method(function(x) x, scale = 1), "no argument `scale`")
  expect_error(create_method(fit, sc = 1), "would use the argument `sc`")
  expect_error(create_method(fit, scale = 0.29 * 100), "almost 29")
  expect_error(create_method(fit, scale = ""), "empty text")
  expect_error(create_method(fit, scale = list(1)), "only text, numbers")
  expect_output(
    print(create_method(fit, scale = 1:2)),
    "2 combinations of `scale`"
  )
  expect_output(print(create_method(fit)), "without settings")
})
