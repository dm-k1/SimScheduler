## A project in a temporary folder with one made-up study. A dataset is one
## random number, so the MCSE is the SD of the numbers / sqrt(datasets).
fake_code <- "
draw <- function(n) rnorm(1, sd = n)
number <- function(condition, dataset) draw(condition$n)
analyse <- function(condition, data, dataset) data.frame(n = condition$n, value = data)
mcse <- function(results) sd(results$value) / sqrt(nrow(results))
summarise_study <- function(results) aggregate(value ~ n, results, mean)
"

fake_plan <- "n,precision_measure,first,batch,precision_target\n1,mcse,10,5,0.2\n2,mcse,10,5,0.4"

fake_project <- function(plan = fake_plan, code = fake_code, name = "fake", ...) {
  folder <- tempfile("project-")
  for (part in c("plan", "studies")) {
    dir.create(file.path(folder, part), recursive = TRUE)
  }
  write_code(folder, code, name)
  write_fake_plan(folder, plan, name, ...)
}

write_code <- function(folder, code, name = "fake") {
  writeLines(code, file.path(folder, "studies", paste0(name, ".R")))
}

## A plan needs only the columns a test is about; the others are added, in the right
## order: `generate` is number(), the rule square_root, and blanks. `complete = FALSE`
## writes the plan as it is.
write_fake_plan <- function(folder, plan, name = "fake", complete = TRUE) {
  file <- file.path(folder, "plan", paste0(name, ".csv"))
  writeLines(plan, file)
  if (!complete) {
    return(file)
  }
  plan <- utils::read.csv(file, colClasses = "character", check.names = FALSE)
  none <- plan$precision_measure == "none"
  added <- list(
    generate = "number",
    sample_size_rule = ifelse(none, "", "square_root"),
    precision_target = "",
    measured_together = ""
  )
  for (column in setdiff(names(added), names(plan))) {
    plan[[column]] <- added[[column]]
  }
  condition <- setdiff(names(plan), c("generate", how_much))
  utils::write.csv(plan[c("generate", condition, how_much)], file, row.names = FALSE, quote = FALSE)
  file
}

project_of <- function(plan) dirname(dirname(plan))

quiet_run <- function(plan, ..., workers = 0, budget = 100) {
  suppressMessages(run_plans(plan, ..., workers = workers, budget = budget))
}

saved_files <- function(plan) {
  sort(list.files(file.path(project_of(plan), "batches"), "^batch_", recursive = TRUE))
}

## The content of every saved file, to see that nothing was touched
snapshot <- function(plan) {
  tools::md5sum(list.files(
    file.path(project_of(plan), "batches"),
    recursive = TRUE,
    full.names = TRUE
  ))
}

## The made-up study, with an analyse() that fails when this is true
failing <- function(when) {
  sub(
    "analyse <- function(condition, data, dataset) ",
    paste0(
      "analyse <- function(condition, data, dataset) if (",
      when,
      ") stop('no fit') else "
    ),
    fake_code,
    fixed = TRUE
  )
}
