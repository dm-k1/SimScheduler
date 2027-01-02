## =====================================================================
##  Which seed belongs to this dataset, analysis or task? And running code from
##  a seed
##
##  All seeds of a study:
##  The master seed of run_simulations()
##    |- a seed per dataset           seed_dataset(): from the function in
##    |    |                          `generate`, the arguments it gets, and the
##    |    |                          number of the dataset
##    |    `- a seed for the analysis seed_analysis(): from the dataset's seed
##    |                               and number, the same for every method
##    |- a seed for the stopping rule seed_stopping(): from the same function and
##    |                               arguments as the data
##    `- a seed for `summarise`       seed_summarise(): from the name of its
##                                    function
##
##  A seed is made from names only: not from the study, the batch, the worker or
##  any order. So the same dataset always gives the same numbers. Every method
##  gets the same data, and starts at the same random numbers. The line of steps
##  makes the seeds, and a worker only uses them.
## =====================================================================

## The master seed must be one whole number that R can use
check_master_seed <- function(seed) {
  whole <- is.numeric(seed) && length(seed) == 1 && (seed %% 1 == 0) %in% TRUE
  if (!whole || abs(seed) > .Machine$integer.max) {
    # nolint next: object_usage_linter. In the message.
    largest <- .Machine$integer.max
    cli::cli_abort(
      "{.arg seed} must be one whole number, at most {largest}.",
      call = called_function()
    )
  }
}

## How seeds are made, saved in every batch. Change it when something here
## gives other seeds: a study is then not continued with a mix of the two
seeds_made_with <- "md5, alphabetical, without method"

## One for each of `datasets`. Not one per batch, so the batch size does not
## change the results
seed_dataset <- function(master_seed, task, datasets) {
  seeds_from("dataset", master_seed, name_of_data(task), datasets)
}

## One for each of `datasets`, from their own seeds. Not the same seed: that
## would repeat the random numbers that made the data. Not one per method, so
## that only the method differs
seed_analysis <- function(dataset_seeds, datasets) {
  seeds_from("analysis", dataset_seeds, "", datasets)
}

## So a measure that draws random numbers (a bootstrap) gives the same
## answer every time. `task`: any of its methods, because they have the same data
seed_stopping <- function(master_seed, task) {
  seeds_from("stopping", master_seed, name_of_data(task))
}

## `name`: that of the function in `summarise`
seed_summarise <- function(master_seed, name) {
  seeds_from("summarise", master_seed, name)
}

## The function in `generate` with what it gets. So an argument for only the
## analysis does not count: rows that differ in nothing else get the same data.
## An argument that is not passed does not count either
name_of_data <- function(task) {
  # without those of the method: `generate` never gets them, also not with `...`
  given <- setdiff(names(task$arguments), of_the_method(task$fns))
  passed <- arguments_for(task$fns$generate, task$arguments[given])
  alphabetical_name(task$row$generate, passed)
}

## Run code from a seed, always with the same generators: also when RNGkind()
## was changed. Afterwards the random state is as it was
from_seed <- function(seed, code) {
  withr::with_seed(
    seed,
    code,
    .rng_kind = "Mersenne-Twister",
    .rng_normal_kind = "Inversion",
    .rng_sample_kind = "Rejection"
  )
}


## ---- How it is done: a change here gives every study other numbers ----------

## A function with its arguments in alphabetical order, whatever order they are
## written in: sample_of(n=10, shape=normal). The same on every computer and
## with any options. Numbers with 15 digits, as in the name of a task
alphabetical_name <- function(name, arguments) {
  arguments <- arguments[sort(as.character(names(arguments)), method = "radix")]
  values <- vapply(
    arguments,
    function(value) {
      if (is.numeric(value)) sprintf("%.15g", value) else as.character(value)
    },
    ""
  )
  parts <- paste0(names(arguments), "=", values, recycle0 = TRUE)
  paste0(name, "(", paste(parts, collapse = ", "), ")")
}

## A seed for each name: the first 31 bits of its MD5 sum, so 0 up to the
## largest integer. Names that look alike get unrelated seeds. Two names have
## the same one only by chance: among 20,000 names, about 1 time in 10 there is
## such a pair
seeds_from <- function(...) {
  # whole numbers written in full: 100000 and not 1e+05
  parts <- lapply(list(...), function(part) {
    if (is.numeric(part)) sprintf("%.0f", part) else enc2utf8(part)
  })
  md5 <- digest::getVDigest("md5")
  sums <- unname(md5(do.call(paste, c(parts, sep = "/")), serialize = FALSE))
  as.integer(
    strtoi(substr(sums, 1, 7), 16L) * 8 + strtoi(substr(sums, 8, 8), 16L) %/% 2
  )
}
