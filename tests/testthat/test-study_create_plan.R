plan_file <- function(env = parent.frame()) {
  withr::local_tempfile(fileext = ".csv", .local_envir = env)
}

test_that("a plan is the design with a column for each number", {
  design <- create_design(shape = c("a", "b"), n = 5L)
  expect_identical(
    create_plan(design, target = c(0.1, 0.2), first_datasets = 20L),
    data.frame(
      shape = c("a", "b"),
      n = 5,
      target = c(0.1, 0.2),
      first_datasets = 20,
      batch = 20
    )
  )
  expect_identical(
    create_plan(create_design(), datasets_needed = 500),
    data.frame(datasets_needed = 500, batch = 1)
  )
})

test_that("a plan with a mistake is refused", {
  refused <- function(why, ..., design = create_design(n = 1:3)) {
    expect_error(create_plan(design, ...), why)
  }
  refused("`first_datasets` is missing", target = 1)
  refused("`target` and `first_datasets` are missing")
  refused("cannot go with `target`", target = 1, datasets_needed = 5)
  refused("`target` must be above 0", target = 0, first_datasets = 5)
  refused("`batch` must be whole", datasets_needed = 5, batch = 1.5)
  refused("2 numbers, but the design has 3 rows", datasets_needed = 5:6)
  refused("one or more rows", design = "n", datasets_needed = 5)
  refused("almost 29", design = data.frame(n = 0.29 * 100), datasets_needed = 5)
  refused(
    "cannot be called `batch`",
    design = data.frame(batch = 1),
    datasets_needed = 5
  )
})

test_that("a CSV file gives the same plan again", {
  file <- plan_file()
  design <- create_design(
    text = c("a, b", "say \"no\"", "\u00e9\u00e9n", "true", "k7"),
    big = c(TRUE, FALSE),
    n = c(100000, 0.1, 1 / 4, 1e-12, NA)
  )
  design$label_empty <- NA_character_
  plan <- create_plan(design, target = 0.0255, first_datasets = 50, batch = 2)
  expect_identical(write_plan(plan, file), file)
  again <- read_plan(file)
  again$label_empty <- as.character(again$label_empty)
  expect_identical(again, plan)
  lines <- readLines(file, encoding = "UTF-8")
  expect_identical(
    lines[1:2],
    c(
      "text,big,n,label_empty,target,first_datasets,batch",
      "\"a, b\",TRUE,100000,,0.0255,50,2"
    )
  )
  expect_false(any(readBin(file, "raw", 1e5) == charToRaw("\r")))
})

test_that("a number has the fewest digits that give it again", {
  expect_identical(number_as_text(0.1 + 0.2), "0.30000000000000004")
  expect_identical(number_as_text(0.0255), "0.0255")
  expect_equal(as.numeric(number_as_text(1 / 3)), 1 / 3)
})

test_that("text that a CSV cannot keep is refused, and the old file stays", {
  file <- plan_file()
  writeLines("old", file)
  for (text in c("007", "TRUE", "1e5", "NA", " a")) {
    plan <- create_plan(create_design(a = text), datasets_needed = 5)
    expect_error(write_plan(plan, file), "`a` would not be the same")
  }
  expect_error(
    write_plan(data.frame(n = 1), file),
    "`target` and `first_datasets` are missing"
  )
  expect_error(
    write_plan(data.frame(n = 0.29 * 100, datasets_needed = 1), file),
    "almost 29"
  )
  expect_identical(readLines(file), "old")
})

test_that("a file that was saved by a spreadsheet can be read", {
  file <- plan_file()
  writeBin(
    c(as.raw(c(0xef, 0xbb, 0xbf)), charToRaw("n,datasets_needed\r\n5,10\r\n")),
    file
  )
  expect_identical(read_plan(file), data.frame(n = 5, datasets_needed = 10))
})
