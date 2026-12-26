## How often does the 95% t interval of a mean contain the true mean?

## One dataset. Both shapes have mean 1
sample_of <- function(design, dataset) {
  switch(design$shape, normal = rnorm(design$n, mean = 1), skewed = rexp(design$n))
}

## Its results: one row
analyse <- function(data, design, dataset) {
  interval <- t.test(data)$conf.int
  data.frame(
    lower = interval[1],
    upper = interval[2],
    covered = interval[1] <= 1 && 1 <= interval[2]
  )
}

## How precise is the coverage now?
mcse <- function(rows) SimScheduler::mcse_proportion(rows$covered)

## The results table
summarise_study <- function(rows) {
  tasks <- unname(split(rows, rows$task))
  do.call(
    rbind,
    lapply(tasks, function(one) {
      data.frame(
        shape = one$shape[1],
        n = one$n[1],
        datasets = nrow(one),
        coverage = mean(one$covered),
        mcse = mcse(one),
        row.names = NULL
      )
    })
  )
}
