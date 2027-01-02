## =====================================================================
##  What does a mode of simulation() run, how far, and what is checked at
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
  if (settings$small) {
    settings$folder <- tempfile(paste0(settings$mode, "-run-"))
    settings$max_failed_datasets <- 0
  }
  # try_managers() takes one study, and run_managers() all of them
  settings$runs <- if (settings$small) {
    settings$studies
  } else {
    list(settings$studies)
  }
  settings
}


## ---- A small copy -----------------------------------------------------------

## The study in another project folder, with what makes it small. Its R file is
## still read where it is, so it finds the files that it sources
small_copy <- function(given, folder, replace) {
  given$home <- normalizePath(given$project, "/")
  given$project <- folder
  given$small <- list(replace = replace)
  given
}

## The simulation with the stand-ins, and only the first setting of each task,
## with all methods: a batch of two datasets and a batch of one. A batch of two
## shows that a dataset does not depend on the one before it. `copies`: the
## environments with the functions of the study, first the one that all can see
small_simulation <- function(simulation, small, copies) {
  for (name in names(small$replace)) {
    original <- get_to_replace(name, copies)
    if (is.null(original)) {
      next
    }
    stand_in <- small$replace[[name]]
    has_it <- Filter(
      function(env) exists(name, env, mode = "function", inherits = FALSE),
      copies
    )
    # one of a package is found in the study before it is found there
    for (env in c(copies[1], has_it)) {
      assign(name, stand_in, env)
    }
    # the study can name it itself, also in a list
    roles <- c("generate", "analyse", "measures", "summarise", "methods")
    found <- intersect(roles, names(simulation))
    simulation[found] <- lapply(simulation[found], swap, original, stand_in)
    simulation$replaced <- c(simulation$replaced, name)
  }
  plan <- simulation$plan[!duplicated(simulation$plan$task), , drop = FALSE]
  rownames(plan) <- NULL
  sizes <- c(2, 1)
  counted <- plan$precision_measure == "measure_count"
  plan$target <- ifelse(counted, sum(sizes), 1e6)
  plan$first_datasets <- ifelse(counted, 0, sum(sizes))
  # so that the first round has exactly these; batches_of() divides them
  plan$batch <- 1
  simulation$plan <- plan
  simulation$batch_sizes <- sizes
  simulation
}

## The function of that name that the study can call: its own, or one of a
## package. NULL: there is none
get_to_replace <- function(name, copies) {
  for (env in c(copies, parent.env(globalenv()))) {
    inherits <- !any(vapply(copies, identical, NA, env))
    found <- get0(name, env, mode = "function", inherits = inherits)
    if (!is.null(found)) {
      return(found)
    }
  }
  NULL
}

## `x`, a function or a list with functions, with another one in its place
swap <- function(x, original, stand_in) {
  if (is.function(x) && identical(x, original, ignore.srcref = TRUE)) {
    return(stand_in)
  }
  if (is.list(x)) {
    x[] <- lapply(x, swap, original, stand_in)
  }
  x
}
