## =====================================================================
##  What a smoke test tries, and drop_failed: checked, and as columns of a plan.
##  In the plan a cell of `smoke` has the batches of that row, "2 1", and is
##  empty for a row that is not tried
## =====================================================================

plan_settings <- c("smoke", "smoke_methods", "drop_failed")

## `plan`, with the settings that are not left out in columns after it
add_settings <- function(plan, smoke, drop_failed) {
  if (!is.null(smoke$rows) || !is.null(smoke$batches)) {
    sizes <- batches_to_try(smoke, plan)
    plan$smoke <- vapply(sizes, paste, "", collapse = " ")
    plan$smoke[lengths(sizes) == 0] <- NA
  }
  if (!is.null(smoke$methods)) {
    plan$smoke_methods <- paste(smoke$methods, collapse = "; ")
  }
  if (drop_failed) {
    plan$drop_failed <- TRUE
  }
  plan
}

## The other way round: the arguments `smoke` and `drop_failed`. In `batches`
## each row has its own, and none when it is not tried
settings_from <- function(plan) {
  smoke <- list()
  # not with $: that also finds smoke_methods
  if (!is.null(plan[["smoke"]])) {
    cells <- trimws(as.character(plan[["smoke"]]))
    cells[is.na(cells)] <- ""
    if (!all(grepl("^([0-9]+( +[0-9]+)*)?$", cells))) {
      cli::cli_abort(
        "{.code smoke} in the plan must be the datasets of each batch, such as {.val 2 1}, or empty for a row that is not tried.",
        call = called_function()
      )
    }
    smoke$batches <- lapply(strsplit(cells, " +"), as.numeric)
  }
  methods <- one_value(plan, "smoke_methods")
  if (!is.null(methods) && !is.na(methods)) {
    smoke$methods <- trimws(strsplit(as.character(methods), ";")[[1]])
  }
  list(smoke = smoke, drop_failed = one_value(plan, "drop_failed") %||% FALSE)
}

## These hold for the whole study, so every row says the same
one_value <- function(plan, name) {
  value <- unique(plan[[name]])
  if (length(value) > 1) {
    cli::cli_abort(
      "{.code {name}} in the plan must be the same in every row.",
      call = called_function()
    )
  }
  value
}

check_drop_failed <- function(drop_failed) {
  if (!isTRUE(drop_failed) && !isFALSE(drop_failed)) {
    cli::cli_abort(
      "{.arg drop_failed} must be TRUE or FALSE.",
      call = called_function()
    )
  }
}


## ---- What a smoke test tries ------------------------------------------------

## The datasets of each batch, for every row of the design; none for a row that
## is not tried. A batch of two shows that a dataset does not depend on the one
## before it
batches_to_try <- function(smoke, design) {
  if (is.list(smoke$batches)) {
    return(smoke$batches)
  }
  sizes <- rep(list(smoke$batches %||% c(2, 1)), nrow(design))
  sizes[!rows_to_try(design, smoke$rows)] <- list(numeric())
  sizes
}

## Which rows have, in every column of `rows`, one of the values given for it
rows_to_try <- function(design, rows) {
  tried <- rep(TRUE, nrow(design))
  for (name in names(rows)) {
    tried <- tried & design[[name]] %in% rows[[name]]
  }
  tried
}

## Does it leave out tasks?
tries_all <- function(simulation) {
  smoke <- simulation$smoke
  all(lengths(batches_to_try(smoke, simulation$design)) > 0) &&
    all(
      names(simulation$methods) %in%
        (smoke$methods %||% names(simulation$methods))
    )
}

## `methods`: those of the study, NULL when they are not known yet
check_smoke <- function(smoke, design, methods) {
  wrong <- function(text) {
    cli::cli_abort(text, call = called_function(), .envir = parent.frame())
  }
  parts <- c("rows", "methods", "batches")
  if (!has_names_of(smoke, parts)) {
    wrong(
      "{.arg smoke} must be a list with {.or {.code {parts}}}, such as {.code list(batches = c(2, 1))}."
    )
  }
  rows <- smoke$rows
  if (!is.null(rows)) {
    if (length(rows) == 0 || !has_names_of(rows, names(design))) {
      wrong(
        "{.code rows} in {.arg smoke} must be a list with columns of the design, such as {.code list(n = 50)}."
      )
    }
    for (name in names(rows)) {
      not_there <- setdiff(rows[[name]], design[[name]])
      if (length(not_there) > 0 || length(rows[[name]]) == 0) {
        wrong(
          "{.code rows} in {.arg smoke}: no row of the design has {.code {name}} = {.val {not_there}}."
        )
      }
    }
    if (!any(rows_to_try(design, rows))) {
      wrong("{.code rows} in {.arg smoke}: no row of the design has all these.")
    }
  }
  given <- smoke$methods
  if (!is.null(given)) {
    # a plan has them in one cell, with a ; in between
    ok <- is.character(given) &&
      length(given) > 0 &&
      !anyNA(given) &&
      !any(grepl(";", given)) &&
      all(given == trimws(given) & given != "")
    if (!ok || !all(given %in% (methods %||% given))) {
      wrong(c(
        "{.code methods} in {.arg smoke} must be names of {.arg methods}.",
        i = if (length(methods) > 0) "They are {.val {methods}}."
      ))
    }
  }
  sizes <- batches_to_try(smoke, design)
  tried <- sizes[lengths(sizes) > 0]
  if (is.list(smoke$batches) && length(tried) == 0) {
    wrong(
      "{.code smoke} in the plan is empty in every row: at least one is tried."
    )
  }
  ok <- function(one) {
    is.numeric(one) && all(one %in% 1:1000) && sum(one) >= 2
  }
  if (length(tried) == 0 || !all(vapply(tried, ok, NA))) {
    wrong(
      "{.code batches} in {.arg smoke} must be the number of datasets of each batch, together 2 or more."
    )
  }
}

## Is it a list in which everything has one of these names, and only once?
has_names_of <- function(x, names) {
  given <- names(x) %||% rep("", length(x))
  is.list(x) &&
    !is.data.frame(x) &&
    all(given %in% names) &&
    !anyDuplicated(given)
}
