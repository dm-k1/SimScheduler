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
## The study's file, its `rfile`, ends with simulation(), after `code`. Gives its
## folder in batches/, by which its results are read once it has run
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
  methods <- methods %||% "NULL"
  # what a plan names must have a name in the file
  if (!grepl("^[A-Za-z_.]+$", methods)) {
    code <- c(code, paste("its_methods <-", methods))
    methods <- "its_methods"
  }
  made <- regexpr(
    "create_measure\\(.+\\)(?=\\([0-9.]+\\))",
    stopping,
    perl = TRUE
  )
  if (made > 0) {
    code <- c(code, paste("its_measure <-", regmatches(stopping, made)))
    regmatches(stopping, made) <- "its_measure"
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
  file.path(folder, "batches", name)
}

project_of <- function(study) dirname(dirname(study))
study_name <- function(study) basename(study)
code_file <- function(study) {
  file.path(project_of(study), "studies", paste0(study_name(study), ".R"))
}
its_plan <- function(study) {
  file.path(project_of(study), "plan", paste0(study_name(study), ".csv"))
}

## Changes the text of a study's file, as its author would
change_study <- function(study, from, to) {
  text <- paste(readLines(code_file(study)), collapse = "\n")
  stopifnot(grepl(from, text, fixed = TRUE))
  writeLines(sub(from, to, text, fixed = TRUE), code_file(study))
}

## What simulation() gets for it: its CSV when it has one, and otherwise the
## plan that the simulation() in its file describes
plan_of <- function(study) {
  if (file.exists(its_plan(study))) {
    return(file.path("plan", basename(its_plan(study))))
  }
  call <- simulation_in(code_file(study))
  call$code[[1]] <- quote(SimScheduler::create_plan)
  call$code$study <- study_name(study)
  call$code$rfile <- file.path("studies", basename(code_file(study)))
  eval(call$code, call$env)
}

## Runs it, from its project folder. Several studies, without a name, run from
## that of the first one, and so everything is saved there
## `max_failed_datasets`: for every setting, in its plan
run_study <- function(..., max_failed_datasets = NULL) {
  given <- list(...)
  are_studies <- !nzchar(names(given) %||% rep("", length(given)))
  studies <- unlist(given[are_studies])
  plans <- lapply(studies, function(study) {
    plan <- plan_of(study)
    if (!is.null(max_failed_datasets)) {
      if (is.character(plan)) {
        plan <- read_plan(its_plan(study))
        plan$study <- study_name(study)
      }
      plan$max_failed_datasets <- max_failed_datasets
    }
    plan
  })
  if (length(plans) == 1) {
    plans <- plans[[1]]
  } else {
    plans <- Map(
      function(plan, study) {
        plan$rfile <- code_file(study)
        plan
      },
      plans,
      studies
    )
  }
  withr::local_dir(project_of(studies[[1]]))
  do.call("simulation", c(list(plans), given[!are_studies]), quote = TRUE)
}
quiet_run <- function(study, ..., workers = 0, budget = 100) {
  suppressMessages(run_study(study, ..., workers = workers, budget = budget))
}

## The study as it is now, to read it after a change without a run, or before the
## first one. As when its CSV file is read
as_it_is_now <- function(study) {
  given <- given_of(study)
  write_whole(file.path(study, "study.rds"), function(partial) {
    saveRDS(given[c("plan", "rfile")], partial)
  })
  study
}

## The same as the package has it inside
given_of <- function(study) {
  plan <- plan_of(study)
  given <- withr::with_dir(
    project_of(study),
    project_given(plan, env = globalenv())
  )
  given$project <- project_of(study)
  given
}
loaded_study <- function(study, seed = 0) load_study(given_of(study), seed)
opened_study <- function(study, seed = NULL) open_study(given_of(study), seed)

## What simulation() would run, without running it. `...`: its arguments
simulation_described <- function(...) {
  call <- sys.call()
  call[[1]] <- quote(SimScheduler::simulation)
  studies <- NULL
  testthat::local_mocked_bindings(
    schedule = function(arguments) studies <<- arguments$studies,
    .package = "SimScheduler"
  )
  eval(call, parent.frame())
  load_study(studies[[1]])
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
    tools::md5sum(files[!basename(files) %in% c("batches.rds", "study.rds")])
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
    max_failed = 5,
    same_datasets = "a",
    group = "g"
  )
  list(
    settings = list(only_first_round = FALSE),
    tasks = list(a = task),
    status = list(g = list(state = state)),
    cores_per_worker = cores
  )
}

## Runs a study with four made-up workers, that give their batches back in an
## order that the test chooses. `first`: gets the batches at the workers, as
## <task>/batch_<number>, and gives the one that is back
run_in_order <- function(study, first, ...) {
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
        id <- names(back)[first(sub(".*batches/[^/]+/", "", names(back)))]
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
