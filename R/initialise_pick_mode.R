## =====================================================================
##  What does a mode of run_simulations() run, how far, and what is checked at
##  the end?
## =====================================================================

## `small`: a copy of the study with a few datasets per task, in a temporary
## folder. `checks`: names of criteria in finalise_check_criteria.R. A full run
## and an estimate need none: they save what is done
modes <- list(
  full = list(small = FALSE, only_first_round = FALSE),
  estimate = list(small = FALSE, only_first_round = TRUE),
  smoke = list(
    small = TRUE,
    only_first_round = FALSE,
    checks = c("every_task_done", "tables_made", "same_again", "cost_known")
  ),
  # the time that stand-ins take says nothing
  dry = list(
    small = TRUE,
    only_first_round = FALSE,
    checks = c("every_task_done", "tables_made", "same_again")
  )
)

## Adds to the settings what their mode says, and `runs`: the files of each run.
## The studies of a full run share their workers. Small ones run one by one, so
## a mistake in one of them does not stop the others
pick_mode <- function(settings) {
  settings <- c(settings, modes[[settings$mode]])
  if (length(settings$studies) == 0) {
    cli::cli_abort("Give at least one study.", call = called_function())
  }
  files <- vapply(
    unlist(settings$studies),
    study_file_of,
    "",
    USE.NAMES = FALSE
  )
  if (settings$small) {
    settings$folder <- tempfile(paste0(settings$mode, "-run-"))
    settings$max_failed <- 0
    if (anyDuplicated(basename(files))) {
      cli::cli_abort(
        "Two studies have the same name.",
        call = called_function()
      )
    }
  }
  settings$runs <- if (settings$small) as.list(files) else list(files)
  settings
}


## ---- A small copy -----------------------------------------------------------

## The study in another project folder, with what makes it small. The working
## folder stays the same, so the study finds the files it sources. Its plan
## is the one in the project folder that it came from
copy_small <- function(study_file, folder, replace) {
  copy <- file.path(folder, "studies", basename(study_file))
  dir.create(dirname(copy), recursive = TRUE, showWarnings = FALSE)
  file.copy(study_file, copy)
  small <- list(
    replace = replace,
    project = normalizePath(project_of(study_file))
  )
  saveRDS(small, small_run_file(copy))
  copy
}

small_run_file <- function(study_file) {
  file.path(project_of(study_file), "small_run.rds")
}

## NULL for a study that is not a small copy
read_small_run <- function(study_file) {
  file <- small_run_file(study_file)
  if (file.exists(file)) readRDS(file)
}

## The simulation with the stand-ins, and only what `smoke` says. The stand-ins
## come among the study's `functions`, before those of a package. Only for
## functions that this study can call
small_simulation <- function(simulation, small, functions) {
  for (name in names(small$replace)) {
    if (exists(name, functions, mode = "function")) {
      assign(name, small$replace[[name]], functions)
    }
  }
  # again, because a stand-in can be one of the functions in it
  again <- attr(simulation, "again")
  simulation <- eval(again$call, again$env)
  smoke <- simulation$smoke
  tried <- rows_to_try(simulation$design, smoke$rows)
  simulation$design <- simulation$design[tried, , drop = FALSE]
  if (!is.null(smoke$methods)) {
    simulation$methods <- simulation$methods[smoke$methods]
  }
  # a batch of two shows that a dataset does not depend on the one before it
  sizes <- smoke$batches %||% c(2, 1)
  measured <- !is.null(simulation$stopping$measure)
  simulation$stopping$target <- if (measured) 1e6 else sum(sizes)
  simulation$stopping$first <- if (measured) sum(sizes) else NA_real_
  # so that the first round has exactly these; batches_of() divides them
  simulation$stopping$batch <- 1
  simulation$batch_sizes <- sizes
  simulation
}


## ---- What a smoke test tries: the argument `smoke` of simulation() ----------

## Which rows have, in every column of `rows`, one of the values given for it
rows_to_try <- function(design, rows) {
  tried <- rep(TRUE, nrow(design))
  for (name in names(rows)) {
    tried <- tried & design[[name]] %in% rows[[name]]
  }
  tried
}

## Does it leave out tasks?
tries_all <- function(simulation) {
  is.null(simulation$smoke$rows) && is.null(simulation$smoke$methods)
}

check_smoke <- function(smoke, simulation) {
  wrong <- function(text) {
    cli::cli_abort(text, call = called_function(), .envir = parent.frame())
  }
  parts <- c("rows", "methods", "batches")
  if (!has_names_of(smoke, parts)) {
    wrong(
      "{.arg smoke} must be a list with {.or {.code {parts}}}, such as {.code list(batches = c(2, 1))}."
    )
  }
  rows <- smoke$rows
  if (!is.null(rows)) {
    design <- simulation$design
    if (length(rows) == 0 || !has_names_of(rows, names(design))) {
      wrong(
        "{.code rows} in {.arg smoke} must be a list with columns of the design, such as {.code list(n = 50)}."
      )
    }
    for (name in names(rows)) {
      not_there <- setdiff(rows[[name]], design[[name]])
      if (length(not_there) > 0 || length(rows[[name]]) == 0) {
        wrong(
          "{.code rows} in {.arg smoke}: no row of the design has {.code {name}} = {.val {not_there}}."
        )
      }
    }
    if (!any(rows_to_try(design, rows))) {
      wrong("{.code rows} in {.arg smoke}: no row of the design has all these.")
    }
  }
  methods <- smoke$methods
  if (!is.null(methods)) {
    there <- names(simulation$methods)
    if (length(methods) == 0 || !all(methods %in% there)) {
      wrong(c(
        "{.code methods} in {.arg smoke} must be names of {.arg methods}.",
        i = if (length(there) > 0) "They are {.val {there}}."
      ))
    }
  }
  sizes <- smoke$batches
  if (!is.null(sizes)) {
    ok <- is.numeric(sizes) && all(sizes %in% 1:1000) && sum(sizes) >= 2
    if (!ok) {
      wrong(
        "{.code batches} in {.arg smoke} must be the number of datasets of each batch, together 2 or more."
      )
    }
  }
}

## Is it a list in which everything has one of these names, and only once?
has_names_of <- function(x, names) {
  given <- names(x) %||% rep("", length(x))
  is.list(x) &&
    !is.data.frame(x) &&
    all(given %in% names) &&
    !anyDuplicated(given)
}
