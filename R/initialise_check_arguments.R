## =====================================================================
##  The arguments of run_simulations(): a wrong one is an error before anything
## runs =====================================================================

## `arguments`: those of run_simulations(). Gives them complete
complete_arguments <- function(arguments) {
  check_no_names(arguments$studies)
  with(arguments, check_mode(mode, replace))
  arguments$budget <- arguments$budget %||% Inf
  check_settings(arguments)
  arguments$show <- pick_show(arguments$show, arguments$mode)
  warn_about_cores(arguments$workers, arguments$cores_per_worker)
  if (!arguments$workers_given && arguments$mode != "dry") {
    tell_about_workers(arguments$cores_per_worker)
  }
  arguments
}

## A wrong setting is an error before anything runs. `Inf` is allowed: no limit
check_settings <- function(settings) {
  check_master_seed(settings$seed)
  must <- function(name, ok, what) {
    value <- settings[[name]]
    if (!(is.numeric(value) && length(value) == 1 && ok(value) %in% TRUE)) {
      cli::cli_abort(
        "{.arg {name}} must be {what}.",
        call = called_function()
      )
    }
  }
  whole <- function(x) x == round(x)
  must(
    "workers",
    function(x) x >= 0 && x < Inf && whole(x),
    "a whole number, 0 or more"
  )
  must(
    "budget",
    function(x) x >= 0,
    "one number of core hours, 0 or more, or NULL for no limit"
  )
  must(
    "cores_per_worker",
    function(x) x >= 1 && x < Inf && whole(x),
    "a whole number, 1 or more"
  )
  must(
    "max_failed",
    function(x) x >= 0 && whole(x),
    "a whole number, 0 or more"
  )
  must("max_lost", function(x) x >= 1 && whole(x), "a whole number, 1 or more")
  must("max_minutes", function(x) x > 0, "one number above 0")
  must("report_minutes", function(x) x > 0, "one number above 0")
  accept <- settings$accept
  if (!is.null(accept) && (!is.character(accept) || anyNA(accept))) {
    cli::cli_abort(
      "{.arg accept} must be the names of changes, as text.",
      call = called_function()
    )
  }
  for (name in c("retry_failed", "check_saved")) {
    if (!isTRUE(settings[[name]]) && !isFALSE(settings[[name]])) {
      cli::cli_abort(
        "{.arg {name}} must be TRUE or FALSE.",
        call = called_function()
      )
    }
  }
}

## More processes than cores make each other slow. It is only a warning: the
## number may be meant
warn_about_cores <- function(workers, cores_per_worker, cores = cores_here()) {
  workers <- max(1, workers) # 0: this process
  asked <- workers * cores_per_worker
  if (asked <= cores) {
    return(invisible())
  }
  # nolint next: object_usage_linter. In the message.
  at_most <- if (cores_per_worker <= cores) {
    paste(cores %/% cores_per_worker, "of these workers")
  } else {
    paste(cores, "cores per worker")
  }
  cli::cli_warn(
    "{workers} worker{?s} x {cores_per_worker} core{?s} = {asked} cores, but there are {cores}. Use at most {at_most}."
  )
}

## For who did not think of it. One core is left for the rest of the computer
tell_about_workers <- function(cores_per_worker, cores = cores_here()) {
  fit <- (cores - 1) %/% cores_per_worker
  if (fit > 1) {
    cli::cli_inform(
      "Running on 1 worker. This computer has {cores} cores: {.code workers = {fit}} can be faster."
    )
  }
}

## The cores this process may use: on a cluster those of the job. The option
## mc.cores counts for parallelly too, but that is how many a function should
## use, and not how many there are
cores_here <- function() {
  ways <- eval(
    formals(parallelly::availableCores)$methods,
    asNamespace("parallelly")
  )
  unname(parallelly::availableCores(methods = setdiff(ways, "mc.cores")))
}

## `replace` is refused where it would do nothing
check_mode <- function(mode, replace) {
  modes <- c("full", "estimate", "smoke", "dry")
  if (!is.character(mode) || length(mode) != 1 || !mode %in% modes) {
    cli::cli_abort(
      "{.arg mode} must be one of {.or {.val {modes}}}.",
      call = called_function()
    )
  }
  if (mode == "dry" && length(replace) == 0) {
    cli::cli_abort(
      c(
        "A dry run needs stand-ins in {.arg replace}.",
        i = "To try the real functions: {.code mode = \"smoke\"}."
      ),
      call = called_function()
    )
  }
  if (mode != "dry" && length(replace) > 0) {
    cli::cli_abort(
      "{.arg replace} is only for {.code mode = \"dry\"}.",
      call = called_function()
    )
  }
  functions <- vapply(replace, is.function, NA)
  if (
    length(replace) > 0 &&
      (is.null(names(replace)) || !all(nzchar(names(replace)), functions))
  ) {
    cli::cli_abort(
      "{.arg replace} must be a list of functions, each with the name it replaces.",
      call = called_function()
    )
  }
}

## A misspelled argument ends up in `...`, where it would be taken for a study
check_no_names <- function(studies) {
  names <- setdiff(names(studies), "")
  if (length(names) > 0) {
    cli::cli_abort(
      c(
        "There is no argument {.arg {names[1]}}.",
        i = "Is it misspelled? Studies are given without a name."
      ),
      call = called_function()
    )
  }
}
