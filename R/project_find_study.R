## =====================================================================
##  Which study is it, and where is what belongs to it? simulation() gets a plan
##  or its parts; the functions that read results get a name, a CSV file or a
##  folder in batches/. Both give the same list, which load_study() reads:
##
##    name        of the study: its folder in batches/
##    plan        what runs: see plan_build.R
##    rfile       the file with the functions. NULL: they come from the session
##    direct      the functions that simulation() got itself: see given_function()
##    env         where simulation() was called: the session
##    project     the folder with batches/ and results/, "." for the working folder
##    home        where `rfile` is seen from, when that is not the project
##    small       only for a small copy: see initialise_pick_mode.R
##    saved       what simulation() saved of it in its last run, if anything
##
##  The last run of a study is in batches/<study>/study.rds: its plan, and its
##  functions when they came from the session. So the study can be found again by
##  its name
## =====================================================================

## ---- For simulation() -------------------------------------------------------

## `plan`: one or more, as the user gave them. A list with one for each study
project_given_all <- function(plan, ...) {
  several <- (is.list(plan) && !is.data.frame(plan)) ||
    (is.character(plan) && length(plan) > 1)
  plans <- if (several) as.list(plan) else list(plan)
  if (length(plans) == 0) {
    cli::cli_abort("{.arg plan} is empty.", call = called_function())
  }
  studies <- lapply(plans, project_given, ...)
  names <- vapply(studies, `[[`, "", "name")
  # a folder on a Mac or Windows makes no difference between a and A
  twice <- names[duplicated(tolower(names))]
  if (length(twice) > 0) {
    cli::cli_abort(
      c(
        "Two plans are the study {.val {twice[1]}}.",
        i = "Give each its own name: {.code create_plan(study = \"...\")}."
      ),
      call = called_function()
    )
  }
  studies
}

## `study` and `rfile`: what the call says, for a plan that does not
project_given <- function(
  plan,
  direct = list(),
  env,
  study = NULL,
  rfile = NULL,
  project = "."
) {
  csv <- if (is.character(plan)) plan
  plan <- plan_given(plan)
  plan_once(list(study = study, rfile = rfile))
  check_given_once(plan, c(list(study = study, rfile = rfile), direct))
  name <- plan$study[1] %||% study %||% name_of_csv(csv) %||% "study"
  check_study_name(name)
  # to see later if the plan and the call have two functions with one name
  direct$analyse$also_in_plan <- if (!is.null(direct$analyse)) {
    direct$analyse$name %in% plan$analyse
  }
  plan <- plan_with_direct(plan, direct)
  rfile <- plan$rfile[1] %||% rfile
  if (!is.null(rfile)) {
    check_named(direct)
    rfile <- find_rfile(rfile, project, csv)
  }
  list(
    name = name,
    plan = plan,
    rfile = rfile,
    direct = direct,
    env = env,
    project = project
  )
}

## The plan with what the call adds: `analyse` for the tasks of which it names
## none, and the names of `methods` and `summarise`
plan_with_direct <- function(plan, direct) {
  not_named <- is.na(plan$analyse %||% rep(NA, nrow(plan)))
  if (!is.null(direct$analyse) && !any(not_named)) {
    cli::cli_abort(
      "{.arg analyse} is in the plan for every task, so {.fn simulation} cannot have it too.",
      call = called_function()
    )
  }
  if (is.null(direct$analyse) && any(not_named)) {
    cli::cli_abort(
      "{.arg analyse} is missing: the function that analyses one dataset.",
      call = called_function()
    )
  }
  plan <- analysis_columns(
    plan,
    lapply(not_named, function(here) if (here) direct$analyse)
  )
  # one without a name is not in the plan, which has only names
  plan_add_once(plan, lapply(direct[c("methods", "summarise")], `[[`, "name"))
}

name_of_csv <- function(csv) {
  if (!is.null(csv)) sub("[.]csv$", "", basename(csv), ignore.case = TRUE)
}

## What can be in the plan or in the call, but not in both. `analyse` can be in
## the plan for some tasks: see plan_with_direct()
check_given_once <- function(plan, given) {
  given <- names(Filter(Negate(is.null), given))
  both <- intersect(
    intersect(given, names(plan)),
    c("study", "rfile", "methods", "summarise")
  )
  if (length(both) > 0) {
    cli::cli_abort(
      "{.arg {both[1]}} is in the plan, so {.fn simulation} cannot have it too.",
      call = called_function()
    )
  }
}

## The name is that of a folder and of files
check_study_name <- function(name) {
  if (!grepl("^[^/\\\\:*?\"<>|.][^/\\\\:*?\"<>|]*$", name)) {
    cli::cli_abort(
      "{.arg study} is the name of a folder, so it cannot be {.val {name}}.",
      call = called_function()
    )
  }
}

## With an R file, everything is looked up there by its name
check_named <- function(direct) {
  nameless <- names(Filter(function(one) isTRUE(one$nameless), direct))
  if (length(nameless) > 0) {
    cli::cli_abort(
      c(
        "With {.arg rfile}, {.arg {nameless[1]}} must have a name.",
        i = "All functions then come from that file: give it a name there."
      ),
      call = called_function()
    )
  }
}

## Seen from the project folder, or else next to the CSV file, for who has only
## these two files. `csv`: NULL for a plan in R
find_rfile <- function(rfile, project, csv) {
  places <- in_project(project, rfile)
  if (!is.null(csv)) {
    places <- c(places, file.path(dirname(csv), basename(rfile)))
  }
  found <- places[file.exists(places) & !dir.exists(places)]
  if (length(found) == 0) {
    cli::cli_abort(
      c(
        "There is no file {.file {rfile}}, where the functions should be.",
        i = "Looked for: {.file {unique(places)}}. The first is seen from the working folder, {.file {getwd()}}."
      ),
      call = called_function()
    )
  }
  if (found[1] == places[1]) rfile else normalizePath(found[1], "/")
}

## A path in the project folder. One that begins at / or C: stays as it is
in_project <- function(project, ...) {
  path <- file.path(...)
  if (project == "." || is_whole_path(path)) path else file.path(project, path)
}

is_whole_path <- function(path) grepl("^([/~\\\\]|[A-Za-z]:)", path)


## ---- For reading ------------------------------------------------------------

## `study`: what the user gives. `env`: where that was: functions that came from
## the session are taken from there when they still have their name
project_find <- function(study, env) {
  force(env)
  if (!is.character(study) || length(study) != 1 || is.na(study)) {
    cli::cli_abort(
      "{.arg study} must be the name of a study, its CSV file, or its folder in {.file batches/}, as text.",
      call = called_function()
    )
  }
  if (grepl("[.]csv$", study, ignore.case = TRUE)) {
    given <- project_given(study, env = env)
    given$saved <- project_saved(given$project, given$name)$simulation
    return(given)
  }
  by_name <- !grepl("[/\\\\]", study)
  folder <- if (by_name) file.path("batches", study) else study
  folder <- sub("/+$", "", folder)
  project <- dirname(dirname(folder))
  found <- if (basename(dirname(folder)) == "batches") {
    project_saved(project, basename(folder))
  }
  if (is.null(found)) {
    there <- dirname(Sys.glob("batches/*/study.rds"))
    # nolint next: object_usage_linter. In the message.
    there <- basename(there)
    cli::cli_abort(
      c(
        "There is no study {.val {study}}: {.file {file.path(folder, 'study.rds')}} is not there.",
        i = "The working folder is {.file {getwd()}}.",
        i = if (length(there) > 0) "It has the studies {.val {there}}.",
        i = "A study that has not run yet, or only with an older version, is found by its CSV file."
      ),
      call = called_function()
    )
  }
  c(
    found[setdiff(names(found), "simulation")],
    list(
      name = basename(folder),
      direct = list(),
      env = env,
      project = project,
      saved = found$simulation
    )
  )
}

study_file <- function(project, name) {
  in_project(project, "batches", name, "study.rds")
}

project_saved <- function(project, name) {
  file <- study_file(project, name)
  if (file.exists(file)) readRDS(file)
}

## After the check of the code, so that a run that stops there leaves it as it
## was. Only when something changed
project_save <- function(opened) {
  given <- opened$given
  now <- list(
    plan = given$plan,
    rfile = given$rfile,
    home = given$home,
    small = given$small,
    simulation = if (is.null(given$rfile)) {
      opened$simulation[names(opened$simulation) != "taken"]
    }
  )
  file <- study_file(given$project, given$name)
  before <- project_saved(given$project, given$name)
  if (!is.null(given$rfile) && identical(before, now)) {
    return(invisible())
  }
  write_whole(file, function(partial) saveRDS(now, partial))
}
