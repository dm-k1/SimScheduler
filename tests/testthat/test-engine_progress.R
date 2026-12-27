## Part of a run: a task that needs 5 datasets and has these
part_of_a_run <- function(state = "running", seconds = c(10, 20, 90), cores = 4) {
  datasets <- data.frame(dataset = seq_along(seconds), seconds, error = rep(NA, length(seconds)))
  task <- list(datasets = datasets, wanted = 5, same_datasets = "a", group = "g")
  list(tasks = list(a = task), status = list(g = list(state = state)), cores_per_batch = cores)
}

test_that("core hours are the seconds times the cores of a batch", {
  expect_equal(hours_spent(part_of_a_run()), 120 * 4 / 3600)
})

test_that("what a task still costs is what it lacks, times its median dataset", {
  expect_equal(hours_expected(part_of_a_run()), c(a = 2 * 20 * 4 / 3600))
  expect_equal(hours_expected(part_of_a_run(seconds = numeric())), c(a = 0))
  expect_equal(hours_expected(part_of_a_run("set aside: why")), c(a = 0))
})
