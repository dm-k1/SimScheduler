plan_of <- function(design, ...) {
  stopping <- list(...)
  if (length(stopping) == 0) {
    stopping <- list(datasets_needed = 2)
  }
  number <- function(...) 1
  as_it_is <- function(data) NULL
  make_plan(do.call(
    function(...) simulation(design, number, as_it_is, ...),
    stopping
  ))
}

test_that("text stays text, numbers are doubles, and NA arguments are not passed", {
  plan <- plan_of(rbind(
    create_design(part = "a b", truth = "true", n = 100000L, q = NA),
    create_design(part = "c", truth = "true", n = 50, q = 0.5)
  ))
  expect_identical(
    arguments_of(plan, 1),
    list(part = "a b", truth = "true", n = 100000)
  )
  expect_identical(
    plan$task,
    c("number_a-b_true_n100000", "number_c_true_n50_q0.5")
  )
})

test_that("TRUE and FALSE are passed as such", {
  plan <- plan_of(create_design(big = c(TRUE, FALSE)))
  expect_identical(arguments_of(plan, 1), list(big = TRUE))
  expect_identical(plan$task, c("number_bigTRUE", "number_bigFALSE"))
})

test_that("the names of tasks do not depend on the kind of data frame or number", {
  design <- create_design(shape = c("b", "a"), n = c(2, 10))
  other <- dplyr::as_tibble(design)
  other$n <- as.integer(other$n)
  other$shape <- factor(other$shape)
  expect_identical(plan_of(other), plan_of(design))
  expect_identical(
    plan_of(design[c(2, 4), ])$task,
    c("number_b_n10", "number_a_n10")
  )
  design$label_size <- 'small'
  grouped <- dplyr::group_by(design, label_size)
  expect_identical(plan_of(grouped), plan_of(design))
  expect_identical(class(plain_design(grouped)), "data.frame")
  # a study that varies nothing
  expect_identical(plan_of(create_design())$task, "number")
})

test_that("there is one number for all rows or one for each", {
  measure <- function(results) NULL
  plan <- plan_of(
    create_design(n = 1:2),
    stop_rule = measure,
    target = c(0.2, 0.4),
    first_datasets = 10L,
    batch = 5L
  )
  expect_identical(plan$target, c(0.2, 0.4))
  expect_identical(plan$first, c(10, 10))
  expect_identical(plan$batch, c(5, 5))
  expect_error(
    plan_of(create_design(n = 1:3), datasets_needed = c(5, 6)),
    "`datasets_needed` has 2 numbers, but the design has 3 rows"
  )
})

test_that("a design with a mistake is refused", {
  refused <- function(design, why) expect_error(plan_of(design), why)
  refused(data.frame(n = c(1, 1)), "same arguments: number_n1")
  refused(data.frame(label_a = c("x", "y"), n = 1), "same arguments")
  # on a Mac and on Windows these would share a folder
  refused(create_design(a = c("x", "X")), "same arguments")
  refused(create_design(label_task = 1), "called `task`")
  refused(create_design(data = 1), "called `data`")
  refused(create_design(n = 1, label_n = 1), "two columns .* `n`")
  refused(create_design(a = c("x", "")), "`a` has an empty text. Use `NA`")
  refused(data.frame(n = numeric()), "one or more rows")
  refused(list(n = 1), "one or more rows")
  refused(data.frame(n = Sys.Date()), "`n` .*only text, numbers")
})

test_that("numbers in a task's name are complete", {
  expect_identical(
    plan_of(create_design(a = c(0.12345, 0.12346)))$task,
    c("number_a0.12345", "number_a0.12346")
  )
})

test_that("the results have no other column with a name that is taken", {
  row <- data.frame(
    generate = "g",
    arg_n = 5,
    arg_q = NA,
    label_size = "big",
    arg_method = "mean",
    target = 2,
    task = "t",
    id = "t/mean"
  )
  expect_setequal(
    taken_columns(row),
    c("task", "dataset", "master_seed", "error", "n", "size", "method")
  )
})
