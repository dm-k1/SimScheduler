## A measure of two means, of which the least precise decides, and a target per
## row. In batches of one, so that a small change in a decision gives another
## number of datasets. Most rows do not notice a given mistake, so these are
## chosen by planting mistakes: do that again after a change here

library(SimScheduler)

sample_of <- function(n) rnorm(n, mean = 1)

interval <- function(data) {
  half <- qnorm(0.975) * sd(data) / sqrt(length(data))
  list(
    measured = data.frame(
      mean = mean(data),
      covered = abs(mean(data) - 1) < half
    )
  )
}

both_means <- create_measure(function(results) {
  c(sd(results$mean) / sqrt(nrow(results)), mcse_proportion(results$covered))
})

table_of <- function(results) {
  aggregate(cbind(mean, covered) ~ n, results, mean)
}

simulation(
  generate = sample_of,
  analyse = interval,
  tasks = data.frame(
    n = c(3, 5, 6, 7, 10, 18, 40),
    .target = c(0.06, 0.03, 0.06, 0.05, 0.03, 0.05, 0.05)
  ),
  precision_measure = both_means(0.05),
  first_datasets = 20,
  batch = 1,
  summarise = table_of
)
