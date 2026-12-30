## How often does the 95% t interval of a mean contain the true mean?

library(SimScheduler)

## One dataset. Both shapes have mean 1
sample_of <- function(shape, n) {
  switch(shape, normal = rnorm(n, mean = 1), skewed = rexp(n))
}

## Its analysis
t_interval <- function(data) {
  interval <- t.test(data)$conf.int
  list(
    measured = data.frame(covered = interval[1] <= 1 && 1 <= interval[2]),
    other = data.frame(lower = interval[1], upper = interval[2])
  )
}

## The results table
coverage_table <- function(results) {
  tasks <- unname(split(results, results$task))
  do.call(
    rbind,
    lapply(tasks, function(one) {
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

simulation(
  design = create_design(shape = c("normal", "skewed"), n = c(10, 50)),
  generate = sample_of,
  analyse = t_interval,
  stop_rule = mcse_of_means,
  target = 0.015,
  first_datasets = 100,
  batch = 50,
  summarise = coverage_table
)
