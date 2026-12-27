## =====================================================================
##  The modes of run_plans()
##
##    full       a run until everything is precise enough: run_scheduler.R
##    estimate   the same run, with `only_first_round`: run_decide_next.R stops after it
##    smoke      a run of a small copy of each plan in a temporary folder, and then its results
##               tables: below
##    dry        the same, with stand-ins for the slow functions: below
## =====================================================================

run_in_mode <- function(plans, study, replace, datasets, settings) {
  settings$only_first_round <- settings$mode == "estimate"
  switch(
    settings$mode,
    full = ,
    estimate = run_studies(plan_files_of(plans, study), settings),
    smoke = ,
    dry = try_studies(plans, study, replace, datasets, settings)
  )
}


## ---- Smoke and dry -----------------------------------------------------------------------

## Every study is tried, also after a problem in another. Gives the progress table
try_studies <- function(plans, study, replace, datasets, settings) {
  folder <- tempfile(paste0(settings$mode, "-run-"))
  if (has_data_frame(plans)) {
    # the plan of the project stays as it is
    study <- copy_study(study, file.path(folder, "given"))
  }
  plan_files <- plan_files_of(plans, study)
  studies <- sub("[.]csv$", "", basename(plan_files))
  if (anyDuplicated(studies)) {
    stop("Two plans have the same name", call. = FALSE)
  }

  outcomes <- lapply(plan_files, function(file) {
    outcome <- tryCatch(
      try_study(file, folder, replace, datasets, settings),
      error = function(e) list(problem = rlang::cnd_message(e))
    )
    name <- sub("[.]csv$", "", basename(file))
    message(name, ": ", outcome$problem %||% outcome$fine)
    outcome
  })

  problems <- !vapply(lapply(outcomes, `[[`, "problem"), is.null, NA)
  if (any(problems)) {
    stop(
      "The ",
      settings$mode,
      " run found a problem in ",
      toString(studies[problems]),
      ". Its files are in ",
      in_code(folder),
      " until you close R",
      call. = FALSE
    )
  }
  not_there <- setdiff(names(replace), unlist(lapply(outcomes, `[[`, "replaced")))
  if (length(not_there) > 0) {
    message("Not used, because no study has a function with that name: ", toString(not_there))
  }
  odd <- unlist(lapply(outcomes, `[[`, "odd"))
  if (length(odd) > 0) {
    warning(
      "Look at these results tables:\n",
      paste0("  ", odd, "\n", collapse = ""),
      "This can come from so few datasets",
      if (settings$mode == "dry") " or from a stand-in",
      ". Otherwise it is a mistake.",
      call. = FALSE
    )
  }
  do.call(rbind, lapply(outcomes, `[[`, "progress"))
}

## One study: list(progress, replaced, odd, fine), or an error that says what is wrong
try_study <- function(plan_file, folder, replace, datasets, settings) {
  settings$max_failed <- 0
  real_plan <- plan_file
  plan_file <- copy_small(plan_file, folder, replace, datasets)
  # a warning about so few datasets, or about made-up numbers, says nothing
  suppressWarnings({
    # with the real functions it can take a while: then every group says that it is done
    quiet <- if (settings$mode == "dry") suppressMessages else identity
    progress <- quiet(run_studies(plan_file, settings))
    wrong <- progress[progress$status != "done", ]
    if (nrow(wrong) > 0) {
      stop(wrong$task[1], ": ", first_error(plan_file, wrong$task) %||% wrong$status[1])
    }
    tables <- tryCatch(
      summarise_plan(plan_file),
      error = function(e) stop("summarise_study(): ", rlang::cnd_message(e))
    )
    task <- progress$task[1]
    method <- if (!is.na(progress$method[1])) progress$method[1]
    saved <- read_batch(plan_file, task, 1, method)
    again <- rerun_batch(plan_file, task, 1, method)
  })
  if (!isTRUE(all.equal(saved$results, again$results))) {
    stop(task, ": a dataset does not give the same results when it is run again")
  }
  replaced <- Filter(
    function(name) exists(name, load_study(plan_file), mode = "function"),
    names(replace)
  )
  odd <- odd_in_tables(tables)
  if (length(odd) > 0) {
    odd <- paste0(sub("[.]csv$", "", basename(plan_file)), ": ", odd)
  }
  fine <- c(
    if (length(odd) > 0) "no errors, but see the warning." else "fine.",
    " Its tables, with numbers that mean nothing:\n  summarise_plan(",
    in_code(plan_file),
    ")",
    if (settings$mode == "smoke") c("\n  ", first_round_cost(real_plan, progress, settings))
  )
  list(progress = progress, replaced = replaced, odd = odd, fine = paste(fine, collapse = ""))
}

## What is odd in the results tables: an empty one, or a number that is not one. An NA is not
## odd: a study can leave a cell empty on purpose. `tables`: what summarise_study() returned, a
## table or a list of them
odd_in_tables <- function(tables, name = NULL) {
  the_table <- if (is.null(name)) "the table" else paste("the table", name)
  if (is.list(tables) && !is.data.frame(tables) && length(tables) > 0) {
    names <- names(tables) %||% rep("", length(tables))
    names <- ifelse(nzchar(names), names, seq_along(tables))
    return(unlist(Map(
      odd_in_tables,
      tables,
      paste0(if (!is.null(name)) paste0(name, "$"), names),
      USE.NAMES = FALSE
    )))
  }
  if (NROW(tables) == 0) {
    return(paste(the_table, "is empty"))
  }
  columns <- as.data.frame(tables)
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

## What the first round of the real plan takes, from the time each task took here
first_round_cost <- function(plan_file, progress, settings) {
  plan <- read_plan(plan_file)
  rounds <- vapply(seq_len(nrow(plan)), function(i) first_round_of(plan[i, ]), 1)
  per_dataset <- progress$core_hours / progress$asked_for
  hours <- sum(per_dataset * rounds[match(progress$task, plan$task)])
  run <- list(settings = settings, cores_per_batch = settings$cores_per_batch)
  paste0(
    "Its first round will take ",
    in_words(hours, "about "),
    " core hours (",
    time_in_words(run, hours),
    "). For the whole study: mode = \"estimate\""
  )
}

in_code <- function(path) paste0("\"", gsub("\\", "/", path, fixed = TRUE), "\"")

## The study's file, for a plan that has no file of its own
copy_study <- function(study, folder) {
  if (is.null(study) || !file.exists(study)) {
    return(study) # plan_files_of() says what is wrong
  }
  dir.create(file.path(folder, "studies"), recursive = TRUE)
  copy <- file.path(folder, "studies", basename(study))
  file.copy(study, copy)
  copy
}

## The plan with a few datasets per task, and the study with the stand-ins at its end. The
## working folder stays the same, so the study finds the files it sources.
copy_small <- function(plan_file, folder, replace, datasets) {
  read_plan(plan_file) # an error here names the real file
  plan <- read_columns(plan_file)
  plan$first <- ifelse(plan$target_type == "count", NA, datasets)
  plan$target <- ifelse(plan$target_type == "count", datasets, 1e6)
  plan$batch <- 1
  copy <- file.path(folder, "plan", basename(plan_file))
  write_plan(plan, copy)

  study <- file.path("studies", sub("csv$", "R", basename(plan_file)))
  code <- readLines(file.path(dirname(dirname(plan_file)), study), warn = FALSE)
  if (length(replace) > 0) {
    stand_ins <- file.path(normalizePath(folder), "stand_ins.rds")
    saveRDS(replace, stand_ins)
    code <- c(code, sprintf("SimScheduler:::use_stand_ins(%s)", deparse1(stand_ins)))
  }
  dir.create(file.path(folder, "studies"), showWarnings = FALSE)
  writeLines(code, file.path(folder, study))
  copy
}

## Called at the end of a study's file: puts the stand-ins among its functions, where they
## come before those of a package. Only for functions that this study can call.
use_stand_ins <- function(file, functions = parent.frame()) {
  stand_ins <- readRDS(file)
  for (name in names(stand_ins)) {
    if (exists(name, functions, mode = "function")) {
      assign(name, stand_ins[[name]], functions)
    }
  }
}

## Why the first dataset that failed did so (NULL: none failed)
first_error <- function(plan_file, tasks) {
  for (task in open_study(plan_file)$tasks) {
    error <- stats::na.omit(task$datasets$error)
    if (task$name %in% tasks && length(error) > 0) {
      return(error[[1]])
    }
  }
}
