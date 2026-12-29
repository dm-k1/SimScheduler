## A project with one made-up study, in a folder that is gone when the test
## ends. A dataset is one random number, so the MCSE is the SD of the numbers /
## sqrt(datasets).
fake_code <- "
draw <- function(n) rnorm(1, sd = n)
number <- function(n) {
  draw(n)
}
as_it_is <- function(data) list(measured = data.frame(value = data))
mcse <- function(results, target) {
  precision <- sd(results$value) / sqrt(nrow(results))
  data.frame(precision, target, needed = nrow(results) * (precision / target)^2)
}
summarise_study <- function(results) aggregate(value ~ n, results, mean)
"

fake_plan <- "arg_n,target_type,first,batch,target\n1,mcse,10,5,0.2\n2,mcse,10,5,0.4"

local_study <- function(
  plan = fake_plan,
  code = fake_code,
  name = "fake",
  ...,
  env = parent.frame()
) {
  folder <- withr::local_tempdir("project-", .local_envir = env)
  for (part in c("plan", "studies")) {
    dir.create(file.path(folder, part), recursive = TRUE)
  }
  write_code(folder, code, name)
  write_fake_plan(folder, plan, name, ...)
}

write_code <- function(folder, code, name = "fake") {
  writeLines(code, file.path(folder, "studies", paste0(name, ".R")))
}

## A plan needs only the columns a test is about; the functions are number() and
## as_it_is()
write_fake_plan <- function(folder, plan, name = "fake", complete = TRUE) {
  file <- file.path(folder, "plan", paste0(name, ".csv"))
  writeLines(plan, file)
  if (complete) {
    plan <- utils::read.csv(file, colClasses = "character", check.names = FALSE)
    for (column in setdiff(c("analyse", "generate"), names(plan))) {
      own <- c(generate = "number", analyse = "as_it_is")[[column]]
      plan <- cbind(stats::setNames(data.frame(own), column), plan)
    }
    utils::write.csv(plan, file, row.names = FALSE, quote = FALSE)
  }
  file
}

project_of <- function(plan) dirname(dirname(plan))

quiet_run <- function(plan, ..., workers = 0, budget = 100) {
  suppressMessages(run_plans(plan, ..., workers = workers, budget = budget))
}

## Every saved batch, called <study>/<task>/batch_<number>
saved_batches <- function(plan) {
  root <- file.path(project_of(plan), "batches")
  folders <- unique(dirname(list.files(
    root,
    "^batches[.]rds$",
    recursive = TRUE
  )))
  batches <- lapply(folders, function(folder) {
    batches <- read_batches(file.path(root, folder))
    names(batches) <- sprintf(
      "%s/batch_%03d",
      folder,
      as.integer(names(batches))
    )
    batches
  })
  do.call(c, batches)
}
saved_files <- function(plan) sort(names(saved_batches(plan)))

## The content of every saved batch and other file, to see that nothing was
## touched
snapshot <- function(plan) {
  files <- list.files(
    file.path(project_of(plan), "batches"),
    recursive = TRUE,
    full.names = TRUE
  )
  c(
    vapply(saved_batches(plan), rlang::hash, ""),
    tools::md5sum(files[basename(files) != "batches.rds"])
  )
}

## The made-up study, with a function that fails when this is true
failing <- function(when) with_number(paste0("if (", when, ") stop('no fit')"))

## The made-up study, with this code at the start of its function
with_number <- function(code) {
  sub(
    "number <- function(n) {",
    paste("number <- function(n, dataset) {", code),
    fake_code,
    fixed = TRUE
  )
}

## A new file, to name inside code: a \ of a Windows path would begin an escape
## there
file_for_code <- function() gsub("\\", "/", tempfile(), fixed = TRUE)

## Two methods on the same made-up data. The second draws random numbers of its
## own
compare_code <- "
compared <- list(
  mean = function(x) mean(x),
  `the median` = function(x) median(x) + rnorm(1, sd = 0.01)
)
sample_of <- function(n) rnorm(n)
centre <- function(data, method) {
  value <- method(data)
  list(measured = data.frame(value), other = data.frame(first = data[1]))
}
summarise_study <- function(results) aggregate(value ~ method, results, mean)
"
compare_plan <- "generate,analyse,arg_n,methods,target_type,target,first,batch
sample_of,centre,5,compared,mcse,0.1,10,5"

local_compare <- function(
  code = compare_code,
  plan = compare_plan,
  env = parent.frame()
) {
  local_study(plan, code, env = env)
}

## Part of a run: a task that needs 5 datasets and has these
part_of_a_run <- function(
  state = "running",
  seconds = c(10, 20, 90),
  cores = 4
) {
  datasets <- data.frame(
    dataset = seq_along(seconds),
    seconds,
    error = rep(NA, length(seconds))
  )
  task <- list(
    datasets = datasets,
    wanted = 5,
    same_datasets = "a",
    group = "g"
  )
  list(
    tasks = list(a = task),
    status = list(g = list(state = state)),
    cores_per_worker = cores
  )
}
