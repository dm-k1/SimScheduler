## A fixed number of datasets, of which some fail: others take their place

library(SimScheduler)

counts_of <- function(rate, dataset) {
  if (dataset %in% c(2, 7)) {
    stop("no counts")
  }
  rpois(5, rate)
}

simulation(
  design = create_design(rate = c(0.5, 4)),
  generate = counts_of,
  analyse = function(data) list(measured = data.frame(total = sum(data))),
  datasets_needed = 9,
  batch = 4
)
