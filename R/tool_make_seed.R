## =====================================================================
##  Making a seed from names, and running code from a seed
##
##  All seeds of a study, and the function that makes them:
##  The master seed of run_simulations()
##    |- a seed per dataset           from the names of the study and the task,
##    |    |                          and its number: dataset_seeds() in
##    |    |                          create_seeds.R
##    |    `- a seed per analysis     from the dataset's seed and number, and
##    |                               the method: analysis_seeds() in
##    |                               create_seeds.R
##    |- a seed per group             for a study's own function in
##    |                               `stop_rule`: group_seed() in
##    |                               track_measure_target.R
##    `- a seed for `summarise`       summary_seed() in finalise_save_tables.R
##
##  A seed is made from names only: not from the batch, the worker or the order.
##  So the same dataset always gives the same numbers, and every method gets the
##  same data.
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

## How seeds are made, saved in every batch. Change it when seeds_from() or one
## of the functions named at the top gives other seeds: a study is then not
## continued with a mix of the two
seeds_made_with <- "md5"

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
