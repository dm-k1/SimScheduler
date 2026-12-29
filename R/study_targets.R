#' Monte Carlo standard error of a proportion
#'
#' For a proportion, such as coverage, power or a type I error rate. A plan with
#' `target_type` `mcse` uses it for every column of `TRUE` and `FALSE`, or 1 and
#' 0; see [plans].
#'
#' The usual formula, `sqrt(p * (1 - p) / n)`, is 0 when all datasets agree. A
#' study would then stop as if it knew the proportion exactly: with a true
#' coverage of 95%, 10 of 10 intervals cover in 6 of 10 runs. So this adds two
#' successes and two failures first (Agresti & Coull, 1998). With many datasets
#' that makes no difference.
#'
#' For a mean, use `sd(x) / sqrt(length(x))`.
#'
#' @param x A logical vector, or one of 0 and 1, without missing values: one
#'   value per dataset.
#' @returns One number.
#' @references Agresti, A., & Coull, B. A. (1998). Approximate is better than
#'   "exact" for interval estimation of binomial proportions. *The American
#'   Statistician, 52*(2), 119-126. \doi{10.1080/00031305.1998.10480550}
#' @family running
#' @export
#' @examples
#' mcse_proportion(rep(c(TRUE, FALSE), c(950, 50)))
#' mcse_proportion(rep(TRUE, 10)) # not 0
mcse_proportion <- function(x) {
  if (length(x) == 0 || !all(x %in% c(0, 1))) {
    cli::cli_abort(
      "{.arg x} must be TRUE or FALSE (or 1 or 0) for every dataset."
    )
  }
  n <- length(x) + 4
  p <- (sum(x) + 2) / n
  sqrt(p * (1 - p) / n)
}

#' How many datasets would reach a target?
#'
#' For the functions in a plan's `target_type`; see [plans]. An MCSE is a spread
#' divided by the square root of the number of datasets, and the spread stays
#' about the same. So half the MCSE takes four times the datasets.
#'
#' It is an estimate, because the spread is one too. That is why [run_plans()]
#' measures again when the new datasets are back. A precision that shrinks in
#' another way needs a calculation of its own.
#'
#' @param mcse_now The Monte Carlo standard error now. One number per quantity.
#' @param mcse_target What it should be at most.
#' @param datasets_now How many datasets it is measured from.
#' @returns The total number of datasets, not the extra ones.
#' @family running
#' @export
#' @examples
#' datasets_needed(0.10, 0.05, datasets_now = 50)
datasets_needed <- function(mcse_now, mcse_target, datasets_now) {
  # signif(): 200.0000000001 is 200, not 201
  ceiling(signif(datasets_now * (mcse_now / mcse_target)^2, 10))
}


## ---- The targets that every study can use -----------------------------------

## A target of the plan's `target_type`. Each task carries its own: see
## target_of()
##   starts_with(row)   how many datasets a task gets at first. `row`: its row
##                      of the plan
##   first_round(row)   how many of these an estimate runs
##   measured           FALSE: its datasets are enough, and nobody reads their
##                      results for it
##   measure            how precise the results are: function(results, target,
##                      measured), with the names of the columns in `measured`.
##                      Of a study's own: (results, target)
##   own                TRUE: a function of the study
new_target <- function(measure, own = FALSE) {
  first <- function(row) row$first
  list(
    starts_with = first,
    first_round = first,
    measured = TRUE,
    measure = measure,
    own = own
  )
}

## `target_type` mcse: of the mean of every numeric column in `measured`, apart
## for each task and each combination of the other columns, such as a method
mcse_of_means <- function(results, target, measured) {
  number <- vapply(
    results[measured],
    function(x) is.numeric(x) || is.logical(x),
    NA
  )
  if (!any(number)) {
    cli::cli_abort("{.code measured} has no column with numbers.")
  }
  belongs_to <- unique(c(
    "task",
    intersect("method", names(results)),
    measured[!number]
  ))
  for (name in measured[number]) {
    if (!all(is.finite(results[[name]]))) {
      cli::cli_abort(
        "{.code measured} has missing or infinite values in the column {.code {name}}."
      )
    }
  }
  # a number for each combination; a missing label is one like any other
  numbered <- lapply(results[belongs_to], function(column) {
    match(column, unique(column))
  })
  quantity <- do.call(paste, unname(numbered))
  if (anyDuplicated(data.frame(quantity, results$dataset))) {
    cli::cli_abort(
      "A dataset has several numbers for one mean: add a column to {.code measured} that says what each belongs to."
    )
  }
  dplyr::bind_rows(lapply(results[measured[number]], function(column) {
    each <- split(column, quantity)
    precision <- vapply(each, mcse_of_mean, 1)
    data.frame(
      precision,
      target,
      needed = datasets_needed(precision, target, lengths(each)),
      row.names = NULL
    )
  }))
}

## A column of 1 and 0 is one of TRUE and FALSE
mcse_of_mean <- function(x) {
  if (all(x %in% c(0, 1))) {
    mcse_proportion(x)
  } else {
    stats::sd(x) / sqrt(length(x))
  }
}

built_in_targets <- list(
  # a fixed number of datasets
  count = list(
    starts_with = function(row) row$target,
    first_round = function(row) min(row$batch, row$target),
    measured = FALSE,
    own = FALSE
  ),
  mcse = new_target(mcse_of_means)
)
