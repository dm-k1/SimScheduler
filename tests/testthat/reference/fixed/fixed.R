## A fixed number of datasets, of which some fail: others take their place

library(SimScheduler)

counts_of <- function(rate, dataset) {
  if (dataset %in% c(2, 7)) {
    stop("no counts")
  }
  rpois(5, rate)
}

simulation(
  generate = counts_of,
  tasks = create_task(rate = c(0.5, 4)),
  analyse = function(data) list(measured = data.frame(total = sum(data))),
  precision_measure = measure_count(9),
  batch = 4
)
