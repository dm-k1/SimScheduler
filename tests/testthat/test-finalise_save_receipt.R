receipt_of <- function(study) {
  file.path(project_of(study), "results", "receipts", "fake.md")
}

test_that("a study that is done has a receipt with its versions, and that stays the same", {
  study <- local_study()
  quiet_run(study, mode = "estimate")
  expect_false(file.exists(receipt_of(study)))
  quiet_run(study)
  lines <- readLines(receipt_of(study))
  # "R version 4.6.2 (2026-10-29)", or "R Under development (unstable)
  # (2026-12-26 r91163)"
  expect_true(
    sub("^R (version )?", "", R.version.string) %in% sub("^R +", "", lines)
  )
  expect_match(lines, paste("^dplyr +", packageVersion("dplyr")), all = FALSE)
  expect_no_match(lines, "Not the same")
  quiet_run(study)
  expect_identical(readLines(receipt_of(study)), lines)
})

test_that("tasks that started with other versions are named", {
  study <- local_study()
  quiet_run(study)
  # as if the second row was added earlier, with an older dplyr
  file <- file.path(
    project_of(study),
    "batches",
    "fake",
    "number_n2",
    "task.rds"
  )
  saved <- readRDS(file)
  saved$time <- as.POSIXct("2020-01-02 03:04")
  part <- if ("dplyr" %in% names(saved$session$otherPkgs)) {
    "otherPkgs"
  } else {
    "loadedOnly"
  }
  saved$session[[part]]$dplyr$Version <- "0.0.1"
  # it has one when dplyr is not from CRAN
  saved$session[[part]]$dplyr$RemoteSha <- NULL
  saveRDS(saved, file)
  quiet_run(study)
  lines <- readLines(receipt_of(study))
  expect_match(lines, "between 2 January 2020, 03:04 and ", all = FALSE)
  apart <- lines[seq(
    which(lines == "Not the same for all settings:"),
    length(lines)
  )]
  older <- which(apart == "dplyr 0.0.1")
  expect_identical(apart[older + 1], "  setting number_n2")
  expect_identical(sum(grepl("^dplyr ", apart)), 2L)
  expect_true("  setting number_n1" %in% apart)
  expect_no_match(apart, "^R ")
})

test_that("versions that cannot be saved are only a warning", {
  local_mocked_bindings(save_receipt = function(...) stop("no space left"))
  study <- local_study()
  expect_warning(
    progress <- quiet_run(study),
    "its receipt is not saved. no space left"
  )
  expect_identical(progress$status, c("done", "done"))
})

## What cached_info() gives, of a task that started with these packages
started_with <- function(versions, ...) {
  session <- list(
    R.version = list(version.string = "R version 4.6.2 (2026-10-29)"),
    running = "an OS",
    platform = "a computer",
    basePkgs = c("base", "stats"),
    loadedOnly = list(...)
  )
  list(versions = versions, session = session)
}

test_that("packages that were loaded and those that the code uses have their version", {
  commit <- strrep("0123456789", 4)
  info <- started_with(
    c(
      base = "4.6.2",
      tools = "4.6.2",
      b = "1.2",
      later = paste("0.1", commit),
      Cran = "3.0 3.0"
    ),
    b = list(Version = "1.2", RemoteSha = commit),
    A = list(Version = "1.2-3", RemoteSha = "1.2-3"),
    tools = list(Version = "4.6.2", Priority = "base")
  )
  expect_identical(
    versions_of(info),
    c(
      R = "4.6.2 (2026-10-29)",
      system = "an OS, a computer",
      b = "1.2 (commit 0123456)",
      A = "1.2.3",
      later = "0.1 (commit 0123456)",
      Cran = "3.0"
    )
  )
  lines <- versions_in_words(list(versions_of(info)))
  expect_identical(
    sub(" .*", "", lines),
    c("R", "system", "A", "b", "Cran", "later")
  )
})

test_that("a version of R in development is written as R names it", {
  info <- started_with(character())
  info$session$R.version$version.string <- "R Under development (unstable) (2026-12-26 r91163)"
  expect_identical(
    versions_of(info)[["R"]],
    "Under development (unstable) (2026-12-26 r91163)"
  )
})

test_that("a package has the same version whether it was loaded or not", {
  loaded <- started_with(c(MASS = "7.3.66"), MASS = list(Version = "7.3-66"))
  later <- started_with(c(MASS = "7.3.66"))
  expect_identical(versions_of(loaded), versions_of(later))
})

test_that("a package that the study uses with :: is there, also when it is not loaded", {
  skip_if_not_installed("MASS")
  code <- sub(
    "draw(n)",
    "if (n > 9) MASS::area(sin, 0, 1) else draw(n)",
    fake_code,
    fixed = TRUE
  )
  study <- local_study(code = code)
  quiet_run(study)
  expect_match(
    readLines(receipt_of(study)),
    paste("^MASS +", packageVersion("MASS")),
    all = FALSE
  )
})

## The call in a receipt, as code
call_in <- function(lines) {
  parse(text = grep("^    simulation\\(", lines, value = TRUE))[[1]]
}

test_that("with the receipt, its plan and the R file the study runs again", {
  study <- planned_study(
    create_plan(
      generate = "number",
      tasks = create_task(n = 1:2),
      precision_measure = measure_count(6),
      batch = 3,
      max_failed_datasets = 7
    )
  )
  writeLines(c(failing("dataset == 2"), own_measure), code_file(study))
  quiet_run(study, seed = 12)
  lines <- readLines(receipt_of(study))
  expect_identical(lines[1], "# fake")
  expect_match(
    lines,
    "^Finished on .*[.] 2 of 2 settings done[.]$",
    all = FALSE
  )
  expect_true("- Seed: 12" %in% lines)
  expect_true("- R file: `studies/fake.R`" %in% lines)
  expect_true("- Datasets: 14, of which 2 failed" %in% lines)
  expect_match(lines, "^- Core hours: ", all = FALSE)
  expect_no_match(lines, "not enough|ignored|stop_if_changed")

  # somewhere else, with only these
  new <- withr::local_tempdir()
  for (file in c("studies/fake.R", "results/receipts/fake.csv")) {
    dir.create(dirname(file.path(new, file)), recursive = TRUE)
    file.copy(file.path(project_of(study), file), file.path(new, file))
  }
  withr::local_dir(new)
  call <- call_in(lines)
  call$workers <- 0
  suppressMessages(eval(call))
  expect_identical(read_results("fake"), read_results(study))
})

test_that("the seed in the receipt is that of the batches, and the finish does not change", {
  study <- local_study()
  quiet_run(study, seed = 3)
  files <- list.files(study, "^batches[.]rds$", recursive = TRUE)
  Sys.setFileTime(file.path(study, files), as.POSIXct("2020-01-02 03:04"))
  quiet_run(study, seed = 3)
  lines <- readLines(receipt_of(study))
  expect_match(lines, "^Finished on 2 January 2020, 03:04[.]", all = FALSE)
  expect_identical(call_in(lines)$seed, 3)
})

test_that("the receipt counts a dataset once, also with methods", {
  study <- local_compare(
    stopping = "precision_measure = measure_count(10), batch = 5"
  )
  quiet_run(study)
  expect_true(
    "- Datasets: 10, of which 0 failed, each with 2 methods" %in%
      readLines(receipt_of(study))
  )
})

test_that("the receipt names changed code that was ignored, and stop_if_changed", {
  study <- local_study()
  quiet_run(study, stop_if_changed = list(stan = "2.36"))
  lines <- readLines(receipt_of(study))
  expect_match(lines, "`stop_if_changed`: stan = 2.36", all = FALSE)
  expect_no_match(lines, "ignored")
  change_study(study, "rnorm(1, sd = n)", "rnorm(1, 0, sd = n)")
  quiet_run(
    study,
    stop_if_changed = list(stan = "2.37"),
    ignore_changed_code = c("draw", "stop_if_changed")
  )
  lines <- readLines(receipt_of(study))
  expect_match(lines, "ignored on .*: .*draw", all = FALSE)
  expect_match(lines, "ignored on .*: .*stop_if_changed", all = FALSE)
  expect_match(lines, "stan = 2.37", all = FALSE)
})

test_that("the receipt says when functions came from the session", {
  withr::local_dir(withr::local_tempdir())
  number <- function(n) rnorm(1, sd = n)
  run <- function(...) {
    suppressMessages(simulation(
      generate = number,
      tasks = create_task(n = 1),
      precision_measure = measure_count(3),
      study = "small",
      workers = 0,
      ...
    ))
    readLines("results/receipts/small.md")
  }
  same <- function(data) list(measured = data.frame(value = data))
  lines <- run(analyse = same)
  expect_match(lines, "came from the R session.*not enough", all = FALSE)
  expect_no_match(lines, "had no name")
  lines <- run(
    analyse = same,
    summarise = function(results) data.frame(rows = nrow(results))
  )
  expect_match(lines, "`summarise` had no name", all = FALSE)
})
