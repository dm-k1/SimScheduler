## Functions in an environment below the global one, as if they were in a script
session <- function(code) {
  env <- new.env(parent = globalenv())
  eval(parse(text = code, keep.source = TRUE), env)
  env
}
study_code <- "
spread <- 2
unused <- 1
draw <- function(n) rnorm(1, sd = spread * n)
make <- function(n) draw(n)
fit <- function(data) list(measured = data.frame(value = data))
table_of <- function(results) data.frame(mean = mean(results$value))
"
run_it <- function(env, ...) {
  call <- quote(SimScheduler::simulation(
    generate = make,
    analyse = fit,
    tasks = SimScheduler::create_task(n = 1),
    precision_measure = SimScheduler::measure_count(4),
    summarise = table_of,
    study = "small",
    workers = 0
  ))
  how <- list(...)
  call[names(how)] <- how
  eval(call, env)
}
quietly <- function(...) suppressMessages(run_it(...))

test_that("what the functions use of the session goes along, and the run says so", {
  withr::local_dir(withr::local_tempdir())
  env <- session(study_code)
  said <- paste(testthat::capture_messages(run_it(env)), collapse = "")
  expect_match(said, "small: taken from your session: ")
  expect_match(said, "`spread` = 2", fixed = TRUE)
  expect_match(said, "draw()", fixed = TRUE)
  expect_no_match(said, "unused")
  # what simulation() gets itself is no news
  expect_no_match(said, "make()", fixed = TRUE)
  # the session itself stays as it was
  expect_identical(environment(env$make), env)
  expect_identical(parent.env(env), globalenv())
})

test_that("real workers have it too", {
  skip_on_cran()
  withr::local_dir(withr::local_tempdir())
  env <- session(study_code)
  quietly(env, study = "here")
  quietly(env, study = "workers", workers = 2)
  expect_identical(read_results("workers"), read_results("here"))
})

test_that("a change in what was taken is a change in the code", {
  withr::local_dir(withr::local_tempdir())
  env <- session(study_code)
  quietly(env)
  env$unused <- 2
  expect_no_error(quietly(env))
  env$spread <- 3
  expect_error(quietly(env), "small/make_n1: spread")
})

test_that("a later session reads the study with the functions of the last run", {
  withr::local_dir(withr::local_tempdir())
  env <- session(study_code)
  quietly(env)
  results <- read_results("small")
  tables <- summarise_results("small")
  expect_equal(tables$mean, mean(results$value))
  again <- quiet_rerun("small", "make_n1", 2)
  expect_match(again$compared$compared, "the same")

  # with the functions in the session, those are used
  env$table_of <- function(results) data.frame(rows = nrow(results))
  expect_message(
    changed <- eval(quote(SimScheduler::summarise_results("small")), env),
    "table_of.* is not as it was in the last run"
  )
  expect_equal(changed$rows, 4)
  env$spread <- 3
  expect_warning(
    again <- suppressMessages(eval(
      quote(SimScheduler::rerun_datasets("small", "make_n1", 2)),
      env
    )),
    "of other code"
  )
  expect_no_match(again$compared$compared, "the same")
})

test_that("functions without a name run, and can be read again", {
  withr::local_dir(withr::local_tempdir())
  make <- function(n) stats::rnorm(1, sd = n)
  precise <- function(results) stats::sd(results$value) / sqrt(nrow(results))
  progress <- suppressMessages(simulation(
    generate = make,
    analyse = function(data, method) {
      list(measured = data.frame(value = method(data)))
    },
    tasks = create_task(n = 1),
    precision_measure = create_measure(precise)(0.5),
    methods = list(
      same = function(x) x,
      times = create_method(function(x, by) x * by, by = c(0.5, 2))
    ),
    summarise = function(results) nrow(results),
    first_datasets = 5,
    workers = 0
  ))
  expect_identical(progress$method, c("same", "times_by0.5", "times_by2"))
  expect_identical(progress$status, rep("done", 3))
  expect_identical(summarise_results("study"), nrow(read_results("study")))
})

test_that("a stand-in takes the place of a function wherever the study has it", {
  withr::local_dir(withr::local_tempdir())
  env <- session(study_code)
  dry <- function(...) {
    quietly(env, mode = "dry", dry_replacements = list(...))
  }
  again <- function(code) eval(parse(text = code), env)
  again("draw <- function(n) stop('too slow')")
  expect_error(quietly(env, mode = "smoke"), "problem in small")
  expect_identical(dry(draw = function(n) rnorm(1))$status, "done")
  # one that simulation() names
  again("draw <- function(n) rnorm(1); fit <- function(data) stop('too slow')")
  quick <- function(data) list(measured = data.frame(value = runif(1)))
  expect_identical(dry(fit = quick)$status, "done")
  # and one of a package
  again(study_code)
  again("draw <- function(n) rexp(1)[[2]]")
  expect_identical(dry(rexp = function(n) c(1, runif(1)))$status, "done")
})

test_that("a function keeps what the one that made it gave it", {
  env <- session(
    "
    twice <- function(x) 2 * x
    times <- function(by) function(x) twice(x) * by
    small <- times(1)
    large <- times(10)
  "
  )
  made <- project_from_session(env)
  both <- made$take(list(small = env$small, large = env$large))
  rm(twice, envir = env)
  expect_equal(both$small(1), 2)
  expect_equal(both$large(1), 20)
  expect_named(made$taken(), "twice")
})

test_that("functions that call each other, and methods of a class, go along", {
  env <- session(
    "
    even <- function(n) if (n == 0) TRUE else odd(n - 1)
    odd <- function(n) if (n == 0) FALSE else even(n - 1)
    show <- function(x) format(structure(x, class = 'mine'))
    format.mine <- function(x, ...) 'my own'
    format.other <- function(x, ...) NULL
  "
  )
  made <- project_from_session(env)
  expect_true(made$take(env$even)(4))
  show <- made$take(env$show)
  expect_contains(names(made$taken()), c("odd", "format.mine"))
  expect_identical(show(1), "my own")
})

test_that("a function of a package stays as it is", {
  made <- project_from_session(globalenv())
  expect_identical(made$take(stats::sd), stats::sd)
  expect_identical(made$take(sum), sum)
  expect_length(made$taken(), 0)
})

test_that("what cannot go to a worker is an error at the start", {
  withr::local_dir(withr::local_tempdir())
  env <- session(study_code)
  env$spread <- textConnection("2")
  withr::defer(close(env$spread))
  expect_error(quietly(env), "`spread` of your session, which cannot go")
  expect_false(dir.exists("batches"))
})

test_that("what was taken is said with its value when that is short", {
  taken <- list(
    cut_off = 0.05,
    kind = "a \"b\"",
    off = FALSE,
    many = 1:3,
    draw = function() 1
  )
  expect_identical(
    taken_in_words(taken),
    c(
      "`cut_off` = 0.05",
      "`kind` = \"a \\\"b\\\"\"",
      "`off` = FALSE",
      "`many`",
      "draw()"
    )
  )
})
