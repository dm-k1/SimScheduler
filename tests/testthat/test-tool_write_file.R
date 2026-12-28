test_that("a file that cannot be written whole leaves the old one as it was", {
  folder <- withr::local_tempdir()
  file <- file.path(folder, "new", "file.txt")
  write_whole(file, function(partial) writeLines("first", partial))
  expect_identical(readLines(file), "first")
  half <- function(partial) {
    writeLines("half", partial)
    stop("stopped here")
  }
  expect_error(write_whole(file, half), "stopped here")
  expect_identical(readLines(file), "first")
})
