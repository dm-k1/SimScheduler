## What the study t_interval runs, and until when. Run this file again after a
## change in it, from the folder of the project: only the CSV counts

library(SimScheduler)

plan <- create_plan(
  create_design(shape = c("normal", "skewed"), n = c(10, 50)),
  target = 0.015,
  first_datasets = 100,
  batch = 50
)
write_plan(plan, "plan/t_interval.csv")
