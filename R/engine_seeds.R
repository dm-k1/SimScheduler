## =====================================================================
##  Seeds
##
##  The master seed of run_plans()
##    |- a seed per dataset           from the names of the study and the task, and its number
##    |    `- a seed per analysis     from the dataset's seed and number, and the method
##    |- a seed per group             for a study's own function in `target_type`
##    `- a seed for summarise_study()
##
##  A seed is made from names only: not from the batch, the worker or the order. So the same
##  dataset always gives the same numbers, and every method gets the same data.
## =====================================================================

## The master seed must be one whole number that R can use
check_master_seed <- function(seed) {
  whole <- is.numeric(seed) && length(seed) == 1 && (seed %% 1 == 0) %in% TRUE
  if (!whole || abs(seed) > .Machine$integer.max) {
    stop("`seed` must be one whole number, at most ", .Machine$integer.max, call. = FALSE)
  }
}

## Not one per batch, so the batch size does not change the results
dataset_seeds <- function(master_seed, study, task, datasets) {
  seeds_from(master_seed, paste(study, task, datasets))
}

analysis_seed <- function(dataset_seed, method, dataset) {
  seeds_from(dataset_seed, paste("analysis", method %||% "", dataset))
}

group_seed <- function(master_seed, study, group) {
  seeds_from(master_seed, paste(study, group, 0))
}

summary_seed <- function(master_seed, study) {
  seeds_from(master_seed, paste(study, "summarise_study", 0))
}

## A seed for each name
seeds_from <- function(seed, names) {
  seeds <- vapply(
    names,
    function(name) digest::digest2int(name, seed = as.integer(seed)),
    1L,
    USE.NAMES = FALSE
  )
  abs(seeds) %% .Machine$integer.max
}

## Run code from a seed, always with the same generators: also when RNGkind() was changed.
## Afterwards the random state is as it was
from_seed <- function(seed, code) {
  withr::with_seed(
    seed,
    code,
    .rng_kind = "Mersenne-Twister",
    .rng_normal_kind = "Inversion",
    .rng_sample_kind = "Rejection"
  )
}
