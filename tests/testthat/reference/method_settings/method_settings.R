## Methods with settings, made by create_method(): one with every combination
## of two settings, the same one again with another value, and one without any.
## Two of them draw random numbers. Some datasets fail with one setting, and
## those are left out of the results

library(SimScheduler)

sample_of <- function(n, spread) rnorm(n, sd = spread)

estimate <- function(data, method) {
  list(measured = data.frame(value = method(data)))
}

resampled <- function(x, trim, draws) {
  if (trim == 0 && max(x) > 2.5) {
    stop("an outlier")
  }
  means <- replicate(draws, mean(sample(x, replace = TRUE), trim = trim))
  mean(means)
}

table_of <- function(results) {
  tasks <- split(results, paste(results$setting, results$method))
  rows <- lapply(tasks, function(one) {
    data.frame(
      setting = one$setting[1],
      method = one$method[1],
      trim = one$trim[1],
      draws = one$draws[1],
      datasets = nrow(one),
      mean = mean(one$value)
    )
  })
  do.call(rbind, unname(rows))
}

simulation(
  generate = sample_of,
  tasks = data.frame(
    n = c(6, 6, 15, 15),
    spread = c(0.5, 1, 0.5, 1),
    .target = c(0.06, 0.06, 0.09, 0.06)
  ),
  analyse = estimate,
  methods = list(
    resampled = create_method(resampled, trim = c(0, 0.2), draws = c(2, 5)),
    resampled = create_method(resampled, trim = 0.4, draws = 5),
    median = function(x) median(x)
  ),
  precision_measure = measure_mcse(0.06),
  first_datasets = 10,
  batch = 3,
  drop_failed = TRUE,
  summarise = table_of
)
