## =====================================================================
##  Is the outcome what the mode of the run asks? initialise_pick_mode.R says
##  what to check. It is about one study, that ran with a few datasets
## =====================================================================

## Gives what each check found (NULL: nothing), or an error with the first
## problem
check_criteria <- function(run, progress) {
  sapply(
    run$settings$checks,
    function(check) criteria[[check]](run, progress),
    simplify = FALSE
  )
}

## No dataset may fail, and the precision can be measured
every_task_done <- function(run, progress) {
  wrong <- which(progress$status != "done")
  if (length(wrong) > 0) {
    # first the ones that caused it, and not those "set aside with" them
    status <- progress$status[wrong]
    wrong <- wrong[order(!startsWith(status, "set aside:"))]
    errors <- lapply(run$tasks[wrong], function(task) {
      stats::na.omit(task$datasets$error)
    })
    with_error <- which(lengths(errors) > 0)
    first <- if (length(with_error) > 0) with_error[[1]] else 1
    # nolint next: object_usage_linter. In the message.
    why <- c(errors[[first]], progress$status[wrong[first]])[[1]]
    names <- c(progress$setting[wrong[first]], progress$method[wrong[first]])
    # nolint next: object_usage_linter. In the message.
    name <- paste(stats::na.omit(names), collapse = "/")
    cli::cli_abort(
      "{name}: {why}",
      call = called_function()
    )
  }
}

## The function `summarise` works. Gives what is odd in its tables, and in the
## results that they are made of
tables_made <- function(run, progress) {
  opened <- run$studies[[1]]
  tasks <- run$tasks[names(opened$tasks)]
  empty <- without_rows(tasks, lapply(tasks, results_of_task, tasks))
  tables <- tryCatch(
    make_tables(opened, results_in_run(run, opened)),
    error = function(e) {
      cli::cli_abort(
        "summarise: {condition_text(e)}",
        call = called_function()
      )
    }
  )
  odd <- c(
    odd_in_tables(tables),
    if (length(empty) > 0) {
      paste(sum(empty), "datasets gave no rows in `measured`")
    }
  )
  if (length(odd) > 0) paste0(opened$name, ": ", odd)
}

## A dataset gives the same results when it is run again
same_again <- function(run, progress) {
  saved <- read_batches(run$tasks[[1]]$folder)[["1"]]
  asked <- list(saved$datasets$dataset)
  names(asked) <- names(run$tasks)[1]
  # the workers are gone by now
  here <- utils::modifyList(run$settings, list(workers = 0))
  again <- partial_run(partial_new(run$tasks, asked, run$seed, here))
  results <- dplyr::bind_rows(lapply(again[[1]], `[[`, "results"))
  if (!isTRUE(all.equal(saved$results, results))) {
    # nolint next: object_usage_linter. In the message.
    task <- progress$setting[1]
    cli::cli_abort(
      "{task}: a dataset does not give the same results when it is run again.",
      call = called_function()
    )
  }
}

## What the first round of the real run takes, from the time each task took
## here. NULL when a task has more settings than the one that was tried: the
## others can take much longer
cost_known <- function(run, progress) {
  simulation <- load_study(run$asked_for)
  if (anyDuplicated(simulation$plan$task) > 0) {
    return(NULL)
  }
  plan <- make_plan(simulation)
  rounds <- vapply(
    run$tasks,
    function(task) task$target$first_round(plan[plan$setting == task$name, ]),
    1
  )
  per_dataset <- progress$core_hours / progress$asked_for
  hours <- sum(per_dataset * rounds)
  workers <- max(1, run$settings$workers)
  paste0(
    "Its first round will take ",
    if (hours / (workers * run$cores_per_worker) >= 0.05) "about ",
    time_in_words(hours, workers, run$cores_per_worker),
    " (",
    hours_in_words(hours),
    " core hours). For the whole study: mode = \"estimate\""
  )
}

criteria <- list(
  every_task_done = every_task_done,
  tables_made = tables_made,
  same_again = same_again,
  cost_known = cost_known
)


## ---- In words ---------------------------------------------------------------

## What the checks of one study say when there is no problem, in lines. `found`:
## from check_criteria()
checks_in_words <- function(run, found) {
  c(
    paste(
      if (length(found$tables_made) > 0) {
        "no errors, but see the warning."
      } else {
        "fine."
      },
      "Its tables, with numbers that mean nothing:"
    ),
    paste0("summarise_results(", in_code(run$studies[[1]]$study_file), ")"),
    found$cost_known
  )
}

## After the last study: an error when one had a problem, and otherwise what to
## look at. `outcomes`: per study what finalise_study() gave, or list(problem)
check_outcomes <- function(outcomes, settings) {
  problems <- !vapply(lapply(outcomes, `[[`, "problem"), is.null, NA)
  if (any(problems)) {
    # nolint next: object_usage_linter. In the message.
    studies <- sub("[.]R$", "", basename(unlist(settings$runs)))
    cli::cli_abort(
      c(
        "The {settings$mode} run found a problem in {studies[problems]}.",
        i = "Its files are in {.file {settings$folder}} until you close R."
      ),
      call = called_function()
    )
  }
  not_there <- setdiff(
    names(settings$dry_replacements),
    unlist(lapply(outcomes, `[[`, "replaced"))
  )
  if (length(not_there) > 0) {
    cli::cli_inform(
      "Not used, because no study has a function with that name: {not_there}"
    )
  }
  odd <- unlist(lapply(outcomes, function(outcome) outcome$found$tables_made))
  if (length(odd) > 0) {
    # nolint next: object_usage_linter. In the message.
    or_stand_in <- if (settings$mode == "dry") " or from a stand-in"
    cli::cli_warn(c(
      "Look at these results:",
      stats::setNames(as_plain_text(odd), rep("*", length(odd))),
      i = "This can come from so few datasets{or_stand_in}. Otherwise it is a mistake."
    ))
  }
}

in_code <- function(path) {
  paste0("\"", gsub("\\", "/", path, fixed = TRUE), "\"")
}


## ---- What is odd in the results tables --------------------------------------

## An empty table, or a number that is not one. An NA is not
## odd: a study can leave a cell empty on purpose. `tables`: what
## `summarise` returned, a table or a list of them
odd_in_tables <- function(tables) {
  names <- names(tables_in(tables))
  one <- !is.list(tables) || is.object(tables) || length(tables) == 0
  unlist(Map(
    odd_in_table,
    tables_in(tables),
    if (one) "the table" else paste("the table", names),
    USE.NAMES = FALSE
  ))
}

odd_in_table <- function(table, the_table) {
  if (NROW(table) == 0) {
    return(paste(the_table, "is empty"))
  }
  if (!is_table(table)) {
    return(NULL)
  }
  columns <- as.data.frame(table)
  unlist(lapply(names(columns), function(column) {
    values <- columns[[column]]
    if (!is.numeric(values)) {
      return(NULL)
    }
    odd <- is.nan(values) | is.infinite(values)
    if (any(odd)) {
      kinds <- toString(unique(as.character(values[odd])))
      paste0(
        the_table,
        " has ",
        kinds,
        " in `",
        column,
        "` (",
        sum(odd),
        " of ",
        length(odd),
        " rows)"
      )
    }
  }))
}
