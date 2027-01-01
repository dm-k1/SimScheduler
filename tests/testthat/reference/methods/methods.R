## Two methods on the same data, one of them with random numbers of its own. The
## measure and the summary draw random numbers too. Some datasets fail with
## one method, so they count for none. Each round is one batch more

library(SimScheduler)

sample_of <- function(shape, n) {
  data <- switch(shape, normal = rnorm(n), skewed = (rexp(n) - 1) / 2)
  data[sample(n)]
}

estimate <- function(data, method) {
  list(
    measured = data.frame(value = method(data)),
    other = data.frame(first = data[1])
  )
}

estimators <- list(
  mean = function(x) mean(x),
  resampled = function(x) {
    if (max(x) > 2.6) {
      stop("an outlier")
    }
    if (max(x) > 2.4) {
      warning("almost an outlier")
    }
    median(sample(x, replace = TRUE))
  }
)

## The largest standard error of the methods, by the bootstrap
bootstrapped <- function(results) {
  by_method <- split(results$value, results$method)
  errors <- vapply(
    by_method,
    function(x) sd(replicate(50, mean(sample(x, replace = TRUE)))),
    1
  )
  max(errors)
}

measure_bootstrap <- create_measure(
  bootstrapped,
  needed = function(now, target, datasets) datasets + 1
)

table_of <- function(results) {
  tasks <- split(results, paste(results$task, results$method))
  rows <- lapply(names(tasks), function(name) {
    one <- tasks[[name]]
    data.frame(
      name = name,
      kind = one$kind[1],
      datasets = nrow(one),
      mean = mean(one$value),
      drawn = mean(sample(one$value, replace = TRUE))
    )
  })
  do.call(rbind, rows)
}

simulation(
  generate = sample_of,
  tasks = data.frame(
    shape = c("normal", "normal", "skewed", "skewed"),
    n = c(8, 20, 8, 20),
    .label_kind = "small",
    .target = c(0.07, 0.05, 0.05, 0.03)
  ),
  analyse = estimate,
  methods = estimators,
  precision_measure = measure_bootstrap(0.05),
  first_datasets = 10,
  batch = 4,
  summarise = table_of
)
