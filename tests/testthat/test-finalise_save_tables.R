saved_table <- function(folder, file) read.csv(file.path(folder, file))

test_that("a table is one file, and a list a file per table with its name", {
  folder <- withr::local_tempdir()
  expect_identical(save_tables(data.frame(a = c(1, NA)), folder), "table.csv")
  expect_identical(
    readLines(file.path(folder, "table.csv")),
    c("\"a\"", "1", "")
  )

  folder <- withr::local_tempdir()
  one <- data.frame(a = 1)
  files <- save_tables(
    list(one, bias = one, `a/b: c` = one, deep = list(er = one), BIAS = one),
    folder
  )
  expect_identical(
    files,
    c("1.csv", "bias.csv", "a_b_c.csv", "deep_er.csv", "bias_1.csv")
  )
  expect_setequal(list.files(folder), files)
})

test_that("names of rows, a matrix and plain numbers are saved too", {
  folder <- withr::local_tempdir()
  square <- matrix(1:4, 2, dimnames = list(c("x", "y"), c("a", "b")))
  save_tables(
    list(matrix = square, numbers = c(low = 1, high = 2), number = 3),
    folder
  )
  expect_equal(
    saved_table(folder, "matrix.csv"),
    data.frame(row = c("x", "y"), a = 1:2, b = 3:4)
  )
  expect_equal(
    saved_table(folder, "numbers.csv"),
    data.frame(name = c("low", "high"), value = 1:2)
  )
  expect_equal(saved_table(folder, "number.csv"), data.frame(value = 3))
})

test_that("it says what is not in the files, and which files are older", {
  folder <- withr::local_tempdir()
  table <- data.frame(a = 1:2)
  table$draws <- list(1:3, 4)
  save_tables(list(old = table["a"]), folder) |> suppressMessages()
  said <- capture_messages(
    files <- save_tables(
      list(new = table, plot = structure(list(1), class = "plot"), none = NULL),
      folder
    )
  )
  expect_identical(files, "new.csv")
  expect_named(saved_table(folder, "new.csv"), "a")
  expect_match(said, "not a table: plot and none", all = FALSE)
  expect_match(said, "Not in new.csv, because it is a list: draws", all = FALSE)
  expect_match(said, "Not from this run.*old.csv", all = FALSE)
})
