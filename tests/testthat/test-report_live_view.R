## A terminal that is not there
local_terminal <- function(env = parent.frame()) {
  local_mocked_bindings(
    can_draw = function() TRUE,
    window_size = function() c(30, 100),
    .env = env
  )
}

test_that("a run shows the dashboard in a terminal, and messages elsewhere", {
  expect_identical(pick_show(NULL, "full"), "messages")
  local_mocked_bindings(
    someone_looks = function() TRUE,
    can_draw = function() TRUE,
    is_rstudio_console = function() TRUE
  )
  expect_identical(pick_show(NULL, "full"), "dashboard")
  expect_identical(pick_show("messages", "full"), "messages")
  expect_identical(pick_show("nothing", "dry"), "nothing")
  expect_identical(pick_show(NULL, "dry"), "messages")
  local_mocked_bindings(can_draw = function() FALSE)
  expect_identical(pick_show(NULL, "full"), "line")
  local_mocked_bindings(is_rstudio_console = function() FALSE)
  expect_identical(pick_show("dashboard", "full"), "messages")
  for (wrong in list("line", 1, NA, ways_to_show, character())) {
    expect_error(pick_show(wrong, "full"), "`progress` must be one of")
  }
})

test_that("a run draws the dashboard, and the last message comes after it", {
  local_terminal()
  said <- capture_messages(capture.output(
    run_simulations(local_study(), workers = 0, progress = "dashboard")
  ))
  expect_match(said, "2 of 2 tasks done", all = FALSE)
  expect_no_match(said, "number_n1: done")
  drawn <- capture.output(suppressMessages(
    run_simulations(local_study(), workers = 0, progress = "dashboard")
  ))
  drawn <- paste(drawn, collapse = "\n")
  expect_match(drawn, "^\033\\[[?]1049h.*Run: running.*\033\\[[?]1049l$")
  expect_no_match(drawn, "Core hours")
})

test_that("an error gives the screen back first, and nothing said is lost", {
  order <- character()
  local_mocked_bindings(
    give_screen_back = function() order <<- c(order, "closed")
  )
  capture.output(withCallingHandlers(
    try(
      on_own_screen({
        message("a message")
        warning("a warning")
        try(stop("caught"), silent = TRUE)
        order <- c(order, "still open")
        stop("an error")
      }),
      silent = TRUE
    ),
    message = function(m) {
      order <<- c(order, "message")
      invokeRestart("muffleMessage")
    },
    warning = function(w) {
      order <<- c(order, "warning")
      invokeRestart("muffleWarning")
    }
  ))
  expect_identical(order, c("still open", "closed", "message", "warning"))
})

test_that("the console of RStudio gets one line", {
  local_mocked_bindings(is_rstudio_console = function() TRUE)
  said <- capture_messages(
    drawn <- capture.output(
      run_simulations(local_study(), workers = 0, progress = "dashboard")
    )
  )
  drawn <- paste(drawn, collapse = "\n")
  expect_match(drawn, "\rRunning 0:00:.* of 2 tasks ready. Time left")
  expect_no_match(drawn, "\033")
  expect_match(said, "number_n1: done", all = FALSE)
})

test_that("nothing is shown when that is asked", {
  expect_silent(run_simulations(local_study(), progress = "nothing"))
})

test_that("it says once that more workers can be faster", {
  expect_message(tell_about_workers(1, cores = 8), "8 cores: `workers = 7`")
  expect_message(tell_about_workers(3, cores = 8), "`workers = 2`")
  expect_no_message(tell_about_workers(4, cores = 8))
  expect_no_message(tell_about_workers(1, cores = 2))
  local_mocked_bindings(cores_here = function() 8)
  expect_message(
    suppressWarnings(run_simulations(local_study())),
    "8 cores: `workers = 7`"
  ) |>
    suppressMessages()
})

test_that("core hours are only there with a budget, or to choose one", {
  said <- function(...) {
    paste(
      capture_messages(run_simulations(local_study(), workers = 0, ...)),
      collapse = ""
    )
  }
  expect_no_match(said(), "ore hours")
  expect_match(said(budget = 5), "Core hours: .* of 5 spent")
  expect_match(said(mode = "estimate"), "The full run after this.*Core hours")
  expect_match(said(mode = "smoke"), "Core hours")
})

test_that("after Ctrl+C it says that what is back is saved", {
  study <- local_study()
  local_mocked_bindings(
    save_batches = function(run, results) {
      rlang::interrupt()
    }
  )
  expect_message(
    tryCatch(
      run_simulations(study, workers = 0),
      interrupt = function(e) NULL
    ),
    "Stopped after .* What was back is saved"
  )
  expect_identical(read_run(project_of(study))$about$state, "stopped")
})
