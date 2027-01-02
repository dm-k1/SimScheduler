## What the study t_interval runs, and until when. Run this file again after a
## change in it, from the folder of the project: only the CSV counts

library(SimScheduler)

plan <- create_plan(
  generate = "sample_of",
  analyse = create_analysis("t_interval", .from_generate = c(truth = "mean")),
  tasks = create_task(shape = c("normal", "skewed"), n = c(10, 50), mean = 1),
  precision_measure = measure_mcse(0.015),
  summarise = "coverage_table",
  first_datasets = 100,
  batch = 50,
  rfile = "studies/t_interval.R"
)
write_plan(plan, "plan/t_interval.csv")

## Then: simulation("plan/t_interval.csv", workers = 2)
