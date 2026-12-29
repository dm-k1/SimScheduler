versions_file <- function(plan) {
  file.path(project_of(plan), "results", "versions", "fake.txt")
}

test_that("a study that is done says with which versions it started, and that stays the same", {
  plan <- fake_project()
  quiet_run(plan, mode = "estimate")
  expect_false(file.exists(versions_file(plan)))
  quiet_run(plan)
  lines <- readLines(versions_file(plan))
  # "R version 4.6.2 (2026-10-29)", or "R Under development (unstable) (2026-12-26 r91163)"
  expect_true(
    sub("^R (version )?", "", R.version.string) %in% sub("^R +", "", lines)
  )
  expect_match(lines, paste("^dplyr +", packageVersion("dplyr")), all = FALSE)
  expect_no_match(lines, "Not the same")
  quiet_run(plan)
  expect_identical(readLines(versions_file(plan)), lines)
})

test_that("tasks that started with other versions are named", {
  plan <- fake_project()
  quiet_run(plan)
  # as if the second row was added earlier, with an older dplyr
  file <- file.path(
    project_of(plan),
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
  saved$session[[part]]$dplyr$RemoteSha <- NULL # it has one when dplyr is not from CRAN
  saveRDS(saved, file)
  quiet_run(plan)
  lines <- readLines(versions_file(plan))
  expect_match(lines, "between 2020-01-02 03:04 and ", all = FALSE)
  apart <- lines[seq(
    which(lines == "Not the same for all tasks:"),
    length(lines)
  )]
  older <- which(apart == "dplyr 0.0.1")
  expect_identical(apart[older + 1], "  task number_n2")
  expect_identical(sum(grepl("^dplyr ", apart)), 2L)
  expect_true("  task number_n1" %in% apart)
  expect_no_match(apart, "^R ")
})

test_that("a dry or smoke run leaves nothing in the project", {
  plan <- fake_project()
  quiet_run(plan, mode = "smoke")
  expect_false(dir.exists(file.path(project_of(plan), "results")))
})

test_that("versions that cannot be saved are only a warning", {
  local_mocked_bindings(save_versions = function(...) stop("no space left"))
  plan <- fake_project()
  expect_warning(
    progress <- quiet_run(plan),
    "its versions are not saved. no space left"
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
  plan <- fake_project(code = code)
  quiet_run(plan)
  expect_match(
    readLines(versions_file(plan)),
    paste("^MASS +", packageVersion("MASS")),
    all = FALSE
  )
})
