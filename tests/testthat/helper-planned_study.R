## The made-up study of local_study(), with its plan in a CSV file
planned_study <- function(
  plan = create_plan(
    generate = "number",
    tasks = data.frame(n = c(1, 2), .target = c(0.15, 0.3)),
    precision_measure = measure_own(0.15),
    first_datasets = 10,
    batch = 5
  ),
  env = parent.frame()
) {
  study <- local_study(env = env)
  writeLines(
    c(
      fake_code,
      own_measure,
      "simulation(",
      "  analyse = as_it_is,",
      "  summarise = summarise_study",
      ")"
    ),
    study
  )
  write_plan(plan, its_plan(study))
  study
}
## A plan has only its name; the study has the measure itself
measure_own <- create_measure(function(results) NULL)
its_plan <- function(study) {
  file.path(project_of(study), "plan", "fake.csv")
}
