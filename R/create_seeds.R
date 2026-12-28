## =====================================================================
##  Seeds
##
##  The master seed of run_plans()
##    |- a seed per dataset           from the names of the study and the task, and its number
##    |    `- a seed per analysis     from the dataset's seed and number, and the method
##    |- a seed per group             for a study's own function in `target_type`
##    `- a seed for summarise_study()
##
##  The queue makes the seeds of the datasets and the analyses, and a worker only uses them.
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
  seeds_from("dataset", master_seed, study, task, datasets)
}

## `method`: NULL in a plan without methods
analysis_seeds <- function(dataset_seeds, method, datasets) {
  seeds_from("analysis", dataset_seeds, method %||% "", datasets)
}

group_seed <- function(master_seed, study, group) {
  seeds_from("group", master_seed, study, group)
}

summary_seed <- function(master_seed, study) {
  seeds_from("summary", master_seed, study)
}

## How seeds are made, saved in every batch. Change it when seeds_from() or a function above
## gives other seeds: a study is then not continued with a mix of the two
seeds_made_with <- "md5"

## A seed for each name: the first 31 bits of its MD5 sum, so 0 up to the largest integer.
## Names that look alike get unrelated seeds. Two names have the same one only by chance: among
## 20,000 names, about 1 time in 10 there is such a pair
seeds_from <- function(...) {
  # whole numbers written in full: 100000 and not 1e+05
  parts <- lapply(list(...), function(part) {
    if (is.numeric(part)) sprintf("%.0f", part) else enc2utf8(part)
  })
  md5 <- digest::getVDigest("md5")
  sums <- unname(md5(do.call(paste, c(parts, sep = "/")), serialize = FALSE))
  as.integer(strtoi(substr(sums, 1, 7), 16L) * 8 + strtoi(substr(sums, 8, 8), 16L) %/% 2)
}

## Batches from before the present way to make seeds can be read, but not continued or made again
check_seeds_made_with <- function(opened) {
  if (opened$old_seeds) {
    stop(
      opened$folder,
      " has batches from an older SimScheduler, which made other seeds. read_results() and",
      " summarise_plan() still work. Move or delete that folder to run the study from the start.",
      call. = FALSE
    )
  }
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
