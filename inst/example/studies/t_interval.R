## How often does the 95% t interval of a mean contain the true mean? These are
## the functions of the study; plan/t_interval.csv says what runs, and with which
## of them

library(SimScheduler)

## One dataset
sample_of <- function(shape, n, mean) {
  switch(shape, normal = rnorm(n, mean), skewed = rexp(n, rate = 1 / mean))
}

## Its analysis. The plan says that the true mean comes from sample_of()
t_interval <- function(data, truth) {
  interval <- t.test(data)$conf.int
  list(
    measured = data.frame(
      covered = interval[1] <= truth && truth <= interval[2]
    ),
    other = data.frame(lower = interval[1], upper = interval[2])
  )
}

## The results table
coverage_table <- function(results) {
  settings <- unname(split(results, results$setting))
  do.call(
    rbind,
    lapply(settings, function(one) {
      data.frame(
        shape = one$shape[1],
        n = one$n[1],
        datasets = nrow(one),
        coverage = mean(one$covered),
        mcse = mcse_proportion(one$covered)
      )
    })
  )
}
