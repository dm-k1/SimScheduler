## The made-up study of local_study(), with its plan in a CSV file
planned_study <- function(
  plan = create_plan(
    create_design(n = c(1, 2)),
    target = c(0.15, 0.3),
    first_datasets = 10,
    batch = 5
  ),
  env = parent.frame()
) {
  study <- local_study(env = env)
  writeLines(
    c(
      fake_code,
      "simulation(",
      "  generate = number,",
      "  analyse = as_it_is,",
      "  stop_rule = mcse,",
      "  summarise = summarise_study",
      ")"
    ),
    study
  )
  write_plan(plan, its_plan(study))
  study
}
its_plan <- function(study) {
  file.path(project_of(study), "plan", "fake.csv")
}
