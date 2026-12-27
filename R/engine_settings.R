## =====================================================================
##  The arguments of run_plans(): a wrong one is an error before anything runs
## =====================================================================

## A wrong setting is an error before anything runs. `Inf` is allowed: no limit
check_settings <- function(settings) {
  check_master_seed(settings$seed)
  must <- function(name, ok, what) {
    value <- settings[[name]]
    if (!(is.numeric(value) && length(value) == 1 && ok(value) %in% TRUE)) {
      stop("`", name, "` must be ", what, call. = FALSE)
    }
  }
  whole <- function(x) x == round(x)
  must("workers", function(x) x >= 0 && x < Inf && whole(x), "a whole number, 0 or more")
  must("budget", function(x) x >= 0, "one number of core hours, 0 or more")
  must("cores_per_batch", function(x) x > 0 && x < Inf, "one number above 0")
  must("max_failed", function(x) x >= 0 && whole(x), "a whole number, 0 or more")
  must("max_lost", function(x) x >= 1 && whole(x), "a whole number, 1 or more")
  must("max_minutes", function(x) x > 0, "one number above 0")
  if (!isTRUE(settings$retry_failed) && !isFALSE(settings$retry_failed)) {
    stop("`retry_failed` must be TRUE or FALSE", call. = FALSE)
  }
}

## `replace` and `datasets` are refused where they would do nothing. `datasets`: NULL when it was
## not given
check_mode <- function(mode, replace, datasets) {
  modes <- c("full", "estimate", "smoke", "dry")
  if (!is.character(mode) || length(mode) != 1 || !mode %in% modes) {
    stop("`mode` must be one of ", toString(dQuote(modes, FALSE)), call. = FALSE)
  }
  if (mode == "dry" && length(replace) == 0) {
    stop(
      "A dry run needs stand-ins in `replace`. To try the real functions: mode = \"smoke\"",
      call. = FALSE
    )
  }
  if (mode != "dry" && length(replace) > 0) {
    stop("`replace` is only for mode = \"dry\"", call. = FALSE)
  }
  functions <- vapply(replace, is.function, NA)
  if (length(replace) > 0 && (is.null(names(replace)) || !all(nzchar(names(replace)), functions))) {
    stop("`replace` must be a list of functions, each with the name it replaces", call. = FALSE)
  }
  if (is.null(datasets)) {
    return(invisible())
  }
  if (!mode %in% c("smoke", "dry")) {
    stop(
      "`datasets` is only for mode = \"smoke\" and \"dry\". Here the plan says how many",
      call. = FALSE
    )
  }
  if (!is.numeric(datasets) || length(datasets) != 1 || !(datasets %in% 2:1000)) {
    stop("`datasets` must be a whole number, 2 or more", call. = FALSE)
  }
}

## A misspelled argument ends up in `...`, where it would be taken for a study
check_no_names <- function(...) {
  names <- setdiff(names(list(...)), "")
  if (length(names) > 0) {
    stop(
      "There is no argument `",
      names[1],
      "`. Is it misspelled? Studies are given without a name",
      call. = FALSE
    )
  }
}
