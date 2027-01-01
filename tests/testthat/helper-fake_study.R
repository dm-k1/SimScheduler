## A project with one made-up study, in a folder that is gone when the test
## ends. A dataset is one random number, so the MCSE is the SD of the numbers /
## sqrt(datasets).
fake_code <- "
draw <- function(n) rnorm(1, sd = n)
number <- function(n) {
  draw(n)
}
as_it_is <- function(data) list(measured = data.frame(value = data))
mcse <- function(results) {
  sd(results$value) / sqrt(nrow(results))
}
summarise_study <- function(results) aggregate(value ~ n, results, mean)
"

own_measure <- "measure_own <- create_measure(mcse)"

## The arguments are code, as text: `design` has the tasks, or the values of one.
## The study's file ends with simulation(), after `code`
local_study <- function(
  design = "tasks = data.frame(n = c(1, 2), .target = c(0.15, 0.3))",
  stopping = "precision_measure = measure_own(0.15), first_datasets = 10, batch = 5",
  code = fake_code,
  name = "fake",
  generate = "number",
  analyse = "as_it_is",
  methods = "NULL",
  env = parent.frame()
) {
  if (!grepl("^(tasks =.*)?$", gsub("\n", " ", design))) {
    design <- paste0("tasks = create_task(", design, ")")
  }
  folder <- withr::local_tempdir("project-", .local_envir = env)
  dir.create(file.path(folder, "studies"))
  file <- file.path(folder, "studies", paste0(name, ".R"))
  has_table <- any(grepl("summarise_study <-", code, fixed = TRUE))
  writeLines(
    c(
      code,
      # after it, so that a test can write another mcse()
      if (any(grepl("mcse <-", code, fixed = TRUE))) own_measure,
      "simulation(",
      if (nzchar(design)) paste0("  ", design, ","),
      paste0("  generate = ", generate, ","),
      paste0("  analyse = ", analyse, ","),
      paste0("  ", stopping, ","),
      paste0(
        "  summarise = ",
        if (has_table) "summarise_study" else "NULL",
        ","
      ),
      paste0("  methods = ", methods),
      ")"
    ),
    file
  )
  file
}

## Changes the text of a study's file, as its author would
change_study <- function(study, from, to) {
  text <- paste(readLines(study), collapse = "\n")
  stopifnot(grepl(from, text, fixed = TRUE))
  writeLines(sub(from, to, text, fixed = TRUE), study)
}

quiet_run <- function(study, ..., workers = 0, budget = 100) {
  suppressMessages(run_simulations(
    study,
    ...,
    workers = workers,
    budget = budget
  ))
}

quiet_rerun <- function(...) suppressMessages(rerun_datasets(...))

## Every saved batch, called <study>/<task>/batch_<number>
saved_batches <- function(study) {
  root <- file.path(project_of(study), "batches")
  folders <- unique(dirname(list.files(
    root,
    "^batches[.]rds$",
    recursive = TRUE
  )))
  batches <- lapply(folders, function(folder) {
    batches <- read_batches(file.path(root, folder))
    names(batches) <- sprintf(
      "%s/batch_%03d",
      folder,
      as.integer(names(batches))
    )
    batches
  })
  do.call(c, batches)
}
saved_files <- function(study) sort(names(saved_batches(study)))

## The content of every saved batch and other file, to see that nothing was
## touched
snapshot <- function(study) {
  files <- list.files(
    file.path(project_of(study), "batches"),
    recursive = TRUE,
    full.names = TRUE
  )
  c(
    vapply(saved_batches(study), rlang::hash, ""),
    tools::md5sum(files[basename(files) != "batches.rds"])
  )
}

## The made-up study, with a function that fails when this is true
failing <- function(when) with_number(paste0("if (", when, ") stop('no fit')"))

## The made-up study, with this code at the start of its function
with_number <- function(code) {
  sub(
    "number <- function(n) {",
    paste("number <- function(n, dataset) {", code),
    fake_code,
    fixed = TRUE
  )
}

## A new file, to name inside code: a \ of a Windows path would begin an escape
## there
file_for_code <- function() gsub("\\", "/", tempfile(), fixed = TRUE)

## Two methods on the same made-up data. The second draws random numbers of its
## own
compare_code <- "
compared <- list(
  mean = function(x) mean(x),
  `the median` = function(x) median(x) + rnorm(1, sd = 0.01)
)
sample_of <- function(n) rnorm(n)
centre <- function(data, method) {
  value <- method(data)
  list(measured = data.frame(value), other = data.frame(first = data[1]))
}
summarise_study <- function(results) aggregate(value ~ method, results, mean)
"
local_compare <- function(
  code = compare_code,
  design = "n = 5",
  stopping = "precision_measure = measure_mcse(0.1), first_datasets = 10, batch = 5",
  analyse = "centre",
  env = parent.frame()
) {
  local_study(
    design,
    stopping,
    code,
    generate = "sample_of",
    analyse = analyse,
    methods = "compared",
    env = env
  )
}

## Part of a run: a task that needs 5 datasets and has these
part_of_a_run <- function(
  state = "running",
  seconds = c(10, 20, 90),
  cores = 4
) {
  datasets <- data.frame(
    dataset = seq_along(seconds),
    seconds,
    error = rep(NA, length(seconds))
  )
  task <- list(
    datasets = datasets,
    wanted = 5,
    same_datasets = "a",
    group = "g"
  )
  list(
    tasks = list(a = task),
    status = list(g = list(state = state)),
    cores_per_worker = cores
  )
}

## Runs a study with four made-up workers, that give their batches back in an
## order that the test chooses. `first`: gets the batches at the workers, as
## <task>/batch_<number>, and gives the one that is back
run_in_order <- function(study, first, ...) {
  folder <- file.path(project_of(study), "batches", study_name(study))
  workers <- function(...) {
    back <- list()
    list(
      size = 4,
      start = function(batch) {
        result <- run_without_globals(
          batch$work$fns,
          do.call(run_batch, batch$work)
        )
        back[[batch$id]] <<- list(id = batch$id, result = result)
      },
      next_back = function(wait) {
        id <- names(back)[first(substring(names(back), nchar(folder) + 2))]
        one <- back[[id]]
        back[[id]] <<- NULL
        one
      },
      stop = function() invisible()
    )
  }
  testthat::local_mocked_bindings(
    start_workers = workers,
    .package = "SimScheduler"
  )
  quiet_run(study, ...)
}
