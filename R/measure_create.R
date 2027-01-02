#' When a setting has enough datasets
#'
#' For `precision_measure` in [simulation()] and [create_plan()]. The number in
#' the call is the target:
#'
#' * `measure_mcse(0.015)`: until the Monte Carlo standard error (MCSE) of the
#'   mean is at most 0.015. For one column in `measured`, with one number per
#'   dataset; see [mcse_of_means()].
#' * `measure_count(500)`: a fixed number of datasets.
#' * `create_measure()` makes one of your own, for several means, or anything
#'   else than a mean.
#'
#' @section A measure of your own:
#' A measure is about one analysis. `precision` is a function that gets the
#' results of that analysis, and gives one number. A smaller number is more
#' precise:
#'
#' ```
#' measure_median <- create_measure(function(results) {
#'   1.25 * sd(results$value) / sqrt(nrow(results))
#' })
#'
#' precision_measure = measure_median(0.02)
#' ```
#'
#' With `methods`, each method is measured by itself, and the least precise one
#' decides. So a measure cannot compare methods: for that, do all of it in one
#' `analyse`.
#'
#' When the analysis gives several numbers, this is where you say what must be
#' precise enough: each of them, or something that combines them. With more than
#' one number, the least precise decides. For two means:
#'
#' ```
#' measure_both <- create_measure(function(results) {
#'   c(sd(results$a), sd(results$b)) / sqrt(nrow(results))
#' })
#' ```
#'
#' Give it a name, as here, in the study's file: a plan has only that name and
#' the number.
#'
#' Its `results` has the columns of `measured`, with `setting`, `method`, `dataset`
#' and the arguments, and nothing else. Using another column, such as one of
#' `other`, is an error: put it in `measured` if the precision needs it.
#'
#' If the quantities need different targets, give the function an argument
#' `target` too. It gets the number in the call, and returns a data frame with
#' the columns `precision` and `target`, and a row per quantity. Here a mean is
#' precise enough when its MCSE is at most `target` times the mean:
#'
#' ```
#' measure_relative <- create_measure(function(results, target) {
#'   data.frame(
#'     precision = sd(results$value) / sqrt(nrow(results)),
#'     target = target * abs(mean(results$value))
#'   )
#' })
#' ```
#'
#' @section How many datasets:
#' If a setting is not precise enough, `needed` says how many datasets would be, and
#' the largest number counts. They run in whole batches, at least one, and then
#' it is measured again. You can normally leave this argument out:
#' [needed_for_mcse()] is right for every precision that halves with four times
#' the datasets, as an MCSE does. For another one, give a function of
#' `(mcse_now, mcse_target, datasets_now)`. It is called for each quantity apart.
#'
#' Stopping on the precision you measured has a small price: results that look
#' precise by chance stop earlier. Take `first_datasets` large enough for a fair
#' estimate of the SD.
#'
#' @param target How small the MCSE must be: one number. For another one per
#'   setting, see [create_task()].
#' @param datasets How many datasets each setting gets.
#' @param precision A function of `(results)` or `(results, target)`, that
#'   measures how precise the results are.
#' @param needed A function that says how many datasets are needed in all.
#' @returns `measure_mcse()` and `measure_count()`: what `precision_measure`
#'   needs. `create_measure()`: a function such as `measure_mcse()`, that you call
#'   with a target.
#' @family running
#' @export
#' @examples
#' measure_mcse(0.015)
#' measure_count(500)
#'
#' measure_median <- create_measure(function(results) {
#'   1.25 * sd(results$value) / sqrt(nrow(results))
#' })
#' measure_median(0.02)
measure_mcse <- function(target) {
  new_measure("measure_mcse", mcse_of_means, needed_for_mcse, target)
}

#' @rdname measure_mcse
#' @export
measure_count <- function(datasets) {
  check_one_number(datasets, "datasets", whole = TRUE)
  new_measure("measure_count", NULL, NULL, datasets)
}

#' @rdname measure_mcse
#' @export
create_measure <- function(precision, needed = needed_for_mcse) {
  if (!takes_arguments(precision, 1, "target")) {
    cli::cli_abort(
      "{.arg precision} must be a function of {.code (results)} or {.code (results, target)}."
    )
  }
  if (!takes_arguments(needed, 3)) {
    cli::cli_abort(
      "{.arg needed} must be a function of {.code (mcse_now, mcse_target, datasets_now)}."
    )
  }
  structure(
    function(target) {
      # the name it is called by: a plan has only that
      name <- name_in_code(sys.call()[[1]])
      new_measure(name, precision, needed, target)
    },
    class = "own_measure"
  )
}

## What `precision_measure` gets. `name`: NULL when it has none. `precision`:
## NULL for a fixed number of datasets, which is then the `target`
new_measure <- function(name, precision, needed, target) {
  check_one_number(target, "target")
  structure(
    list(
      name = name,
      precision = precision,
      needed = needed,
      target = as.double(target)
    ),
    class = "simulation_measure"
  )
}

#' @export
print.simulation_measure <- function(x, ...) {
  cat("Until ", measure_in_words(x$name, x$target), "\n", sep = "")
  invisible(x)
}

#' @export
print.own_measure <- function(x, ...) {
  cat(
    "A measure: call it with a target, and give that as `precision_measure`\n"
  )
  invisible(x)
}

measure_in_words <- function(name, target) {
  target <- toString(unique(target))
  if (identical(name, "measure_count")) {
    paste(target, "datasets each")
  } else {
    paste0(name %||% "the measure", "() is at most ", target)
  }
}

check_one_number <- function(x, name, whole = FALSE) {
  if (length(x) > 1) {
    cli::cli_abort(
      c(
        "{.arg {name}} must be one number.",
        i = "For another one per task, use {.arg .target} in {.fn create_task}."
      ),
      call = called_function()
    )
  }
  check_numbers(x, name, whole = whole)
}

## Is it something for `precision_measure`? `argument`: the name it has there
measure_check <- function(measure, argument = "precision_measure") {
  if (!inherits(measure, "simulation_measure")) {
    cli::cli_abort(
      "{.arg {argument}} must be a measure with its number, such as {.code measure_mcse(0.02)} or {.code measure_count(500)}.",
      call = called_function()
    )
  }
  ready <- ready_made()[[measure$name %||% ""]]
  if (!is.null(ready) && !identical(ready$precision, measure$precision)) {
    cli::cli_abort(
      "A measure of your own cannot be called {.fn {measure$name}}: SimScheduler has one with that name.",
      call = called_function()
    )
  }
}

ready_made <- function() {
  list(measure_mcse = measure_mcse(1), measure_count = measure_count(1))
}

## The measure that a plan names: one of SimScheduler, or of the study
measure_by_name <- function(name, env) {
  ready <- ready_made()[[name]]
  if (!is.null(ready)) {
    return(ready)
  }
  own <- plan_function(name, env, "precision_measure")
  if (!inherits(own, "own_measure")) {
    cli::cli_abort(
      "{.fn {name}} is no measure: make it with {.fn create_measure}.",
      call = called_function()
    )
  }
  measure <- own(1)
  measure$name <- name
  measure
}
