## How often does the 95% t interval of a mean contain the true mean?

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
summarise_study <- function(results) {
  tasks <- unname(split(results, results$task))
  do.call(
    rbind,
    lapply(tasks, function(one) {
      data.frame(
        shape = one$shape[1],
        n = one$n[1],
        datasets = nrow(one),
        coverage = mean(one$covered),
        mcse = SimScheduler::mcse_proportion(one$covered)
      )
    })
  )
}
