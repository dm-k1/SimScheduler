plan_file <- function(env = parent.frame()) {
  withr::local_tempfile(fileext = ".csv", .local_envir = env)
}
make <- function(shape, n) NULL
count <- measure_count(5)

test_that("a plan has all combinations, with the arguments spelled out and the defaults", {
  plan <- create_plan(
    generate = make,
    tasks = create_task(
      shape = c("a", "b"),
      n = c(5L, 10L),
      .label_kind = "small"
    ),
    precision_measure = measure_mcse(0.1)
  )
  expect_identical(
    plan,
    data.frame(
      task = 1,
      generate = "make",
      arg_make_shape = c("a", "a", "b", "b"),
      arg_make_n = c(5, 10, 5, 10),
      label_kind = "small",
      precision_measure = "measure_mcse",
      target = 0.1,
      first_datasets = 100,
      batch = 50
    )
  )
  # a study that varies nothing, and a fixed number
  expect_identical(
    create_plan(generate = "make", precision_measure = measure_count(500)),
    data.frame(
      task = 1,
      generate = "make",
      precision_measure = "measure_count",
      target = 500,
      first_datasets = 0,
      batch = 50
    )
  )
})

test_that("tasks can have functions and options of their own", {
  other <- function(k) NULL
  plan <- create_plan(
    generate = make,
    tasks = list(
      create_task(n = 1:2, shape = "a"),
      create_task(shape = "b", n = 7, .target = 0.2, .batch = 3),
      create_task(k = 1, .generate = other, .precision_measure = count),
      create_task(
        k = 2,
        .generate = "other",
        .first_datasets = 30,
        .analyse = "f"
      )
    ),
    precision_measure = measure_mcse(0.1)
  )
  expect_identical(plan$generate, c("make", "make", "make", "other", "other"))
  expect_identical(plan$arg_make_n, c(1, 2, 7, NA, NA))
  expect_identical(plan$arg_other_k, c(NA, NA, NA, 1, 2))
  expect_identical(plan$target, c(0.1, 0.1, 0.2, 5, 0.1))
  expect_identical(plan$first_datasets, c(100, 100, 100, 0, 30))
  expect_identical(plan$batch, c(50, 50, 3, 50, 50))
  expect_identical(plan$analyse, c(NA, NA, NA, NA, "f"))
})

test_that("a data frame gives the same as create_task()", {
  made <- function(tasks) {
    create_plan(generate = make, tasks = tasks, precision_measure = count)
  }
  table <- data.frame(
    shape = c("a", "b"),
    n = 1:2,
    .target = c(NA, 9),
    .batch = c(3, NA)
  )
  expect_identical(
    made(table),
    made(list(
      create_task(shape = "a", n = 1, .batch = 3),
      create_task(shape = "b", n = 2, .target = 9)
    ))
  )
  expect_identical(made(table)$batch, c(3, 50))
  expect_identical(made(dplyr::as_tibble(table)), made(table))
  expect_error(made(data.frame(n = 1, .taget = 1)), "cannot be called `.taget`")
  expect_error(
    made(data.frame(n = 1, .precision_measure = "x")),
    "cannot be called `.precision_measure`"
  )
  # one task needs no list
  expect_identical(nrow(made(create_task(n = 1))), 1L)
  expect_error(made(5), "`tasks` must be a list")
  expect_error(made(table[0, ]), "`tasks` must be a list")
})

test_that("a plan with a mistake is refused", {
  refused <- function(why, ..., precision_measure = count, generate = make) {
    expect_error(
      create_plan(
        generate = generate,
        precision_measure = precision_measure,
        ...
      ),
      why
    )
  }
  refused("`precision_measure` is missing", precision_measure = NULL)
  refused("must be a measure with its number", precision_measure = measure_mcse)
  refused("must be a measure with its number", precision_measure = 0.1)
  refused("`generate` is missing", generate = NULL)
  expect_error(
    create_plan(generate = function(n) 1, precision_measure = count),
    "a function with a name"
  )
  refused("must be a function, or its name", generate = 5)
  refused("unused argument", worker = 1)
  refused("no argument `m`.*create_analysis", tasks = create_task(m = 1))
  refused("no argument `target`", tasks = create_task(target = 2))
  refused("must be a list with what", tasks = list(5))
  refused("`batch` must be whole", batch = 1.5)
  refused("`batch` must be one number", batch = 1:2)
  refused("`first_datasets` must be one number", first_datasets = 1:2)
  refused("almost 29", tasks = create_task(n = 0.29 * 100))
  refused(
    "text in one setting and a number",
    tasks = list(
      create_task(n = 1),
      create_task(n = "a")
    )
  )
  refused(
    "must be whole numbers, 2 or more",
    first_datasets = 1,
    precision_measure = measure_mcse(1)
  )
  refused("a measure with a name", precision_measure = create_measure(mean)(1))
  # the function is not there, so the study says it later
  expect_identical(
    create_plan(
      generate = "make",
      tasks = create_task(m = 1),
      precision_measure = count
    )$arg_make_m,
    1
  )
})

test_that("first_datasets does nothing with a fixed number, and says so", {
  made <- function(...) {
    create_plan(..., generate = make, precision_measure = count)
  }
  expect_warning(
    plan <- made(first_datasets = 5),
    "does nothing with `measure_count\\(\\)`"
  )
  expect_identical(plan$first_datasets, 0)
  expect_error(made(first_datasets = 6), "larger than the number")
  expect_no_warning(made(first_datasets = 0))
  # a general one is for the tasks that are measured
  expect_no_warning(
    plan <- made(
      tasks = list(
        create_task(n = 1),
        create_task(n = 2, .precision_measure = measure_mcse(1))
      ),
      first_datasets = 20
    )
  )
  expect_identical(plan$first_datasets, c(0, 20))
})

test_that("a CSV file gives the same plan again", {
  file <- plan_file()
  plan <- create_plan(
    tasks = data.frame(
      shape = c("a, b", "say \"no\"", "\u00e9\u00e9n", "true", "k7"),
      n = c(100000, 0.1, 1 / 4, 1e-12, NA),
      .label_big = c(TRUE, FALSE, TRUE, TRUE, TRUE),
      .label_empty = NA_character_
    ),
    generate = make,
    precision_measure = measure_mcse(0.0255),
    first_datasets = 50,
    batch = 2
  )
  expect_identical(write_plan(plan, file), file)
  again <- read_plan(file)
  again$label_empty <- as.character(again$label_empty)
  expect_equal(again, plan)
  lines <- readLines(file, encoding = "UTF-8")
  expect_identical(
    lines[1:2],
    c(
      "task,generate,arg_make_shape,arg_make_n,label_big,label_empty,precision_measure,target,first_datasets,batch",
      "1,make,\"a, b\",100000,TRUE,,measure_mcse,0.0255,50,2"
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
    plan <- create_plan(
      generate = make,
      tasks = create_task(shape = text),
      precision_measure = count
    )
    expect_error(
      write_plan(plan, file),
      "`arg_make_shape` would not be the same"
    )
  }
  expect_error(write_plan(data.frame(n = 1), file), "no column `task`")
  plan$arg_make_n <- 0.29 * 100
  expect_error(write_plan(plan, file), "almost 29")
  expect_identical(readLines(file), "old")
})

test_that("a file that was saved by a spreadsheet can be read", {
  file <- plan_file()
  writeBin(
    c(as.raw(c(0xef, 0xbb, 0xbf)), charToRaw("generate,target\r\nf,10\r\n")),
    file
  )
  expect_identical(read_plan(file), data.frame(generate = "f", target = 10))
})

test_that("drop_failed is a column only when it is used, and the same again from the CSV", {
  number <- function(n) 1
  same <- function(data) NULL
  made <- function(...) {
    create_plan(
      generate = number,
      tasks = create_task(n = 1:3),
      precision_measure = count,
      ...
    )
  }
  expect_false("drop_failed" %in% names(made()))
  expect_error(made(drop_failed = NA), "`drop_failed` must be")
  plan <- made(drop_failed = TRUE)
  file <- plan_file()
  write_plan(plan, file)
  expect_identical(read_plan(file), plan)
  planned <- simulation_described(plan = file, analyse = same)
  inside <- simulation_described(
    generate = number,
    analyse = same,
    tasks = create_task(n = 1:3),
    precision_measure = count,
    drop_failed = TRUE
  )
  expect_identical(planned$plan, inside$plan)
  expect_true(drop_failed_from(planned$plan))
})

test_that("max_failed_datasets is for the whole plan or a task, and a column only when it is used", {
  number <- function(n) 1
  made <- function(..., tasks = create_task(n = 1:2)) {
    create_plan(
      generate = number,
      analyse = "same",
      tasks = tasks,
      precision_measure = measure_count(5),
      ...
    )
  }
  expect_false("max_failed_datasets" %in% names(made()))
  expect_identical(made(max_failed_datasets = 5), made())
  expect_identical(made(max_failed_datasets = 0)$max_failed_datasets, c(0, 0))
  plan <- made(
    max_failed_datasets = 8,
    tasks = list(
      create_task(n = 1:2, .max_failed_datasets = 0),
      create_task(n = 3)
    )
  )
  expect_identical(plan$max_failed_datasets, c(0, 0, 8))
  table <- data.frame(n = 1:2, .max_failed_datasets = c(NA, 2))
  expect_identical(made(tasks = table)$max_failed_datasets, c(5, 2))
  file <- plan_file()
  write_plan(plan, file)
  expect_identical(read_plan(file), plan)
  # an empty cell is the usual number
  plan$max_failed_datasets[3] <- NA
  expect_identical(plan_check(plan)$max_failed_datasets, c(0, 0, 5))

  for (wrong in list(-1, 1.5, "a", NA_real_, Inf)) {
    expect_error(
      made(max_failed_datasets = wrong),
      "`max_failed_datasets` must"
    )
    expect_error(
      create_task(n = 1, .max_failed_datasets = wrong),
      "`.max_failed_datasets` must"
    )
  }
  expect_error(made(max_failed_datasets = 1:2), "must be one number")
  plan$max_failed_datasets <- "a"
  expect_error(plan_check(plan), "`max_failed_datasets` must")
})
