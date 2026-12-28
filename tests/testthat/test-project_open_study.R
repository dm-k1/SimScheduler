test_that("a task that is opened starts with the first round, whatever is saved", {
  plan <- fake_project()
  progress <- quiet_run(plan)
  expect_true(all(progress$asked_for > 10))
  tasks <- open_study(plan)$tasks
  expect_equal(unname(vapply(tasks, `[[`, 1, "wanted")), c(10, 10))
  expect_equal(unname(vapply(tasks, function(task) nrow(task$datasets), 1L)), progress$asked_for)
})
