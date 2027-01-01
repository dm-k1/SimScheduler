#' Monte Carlo standard error of a proportion
#'
#' For a proportion, such as coverage, power or a type I error rate.
#' [mcse_of_means()] uses it for every column of `TRUE` and `FALSE`, or 1 and 0.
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
#' The default of `needed` in [create_measure()]. An MCSE is a spread
#' divided by the square root of the number of datasets, and the spread stays
#' about the same. So half the MCSE takes four times the datasets.
#'
#' It is an estimate, because the spread is one too. That is why
#' [run_simulations()] measures again when the new datasets are back. A
#' precision that shrinks in another way needs a calculation of its own.
#'
#' @param mcse_now The Monte Carlo standard error now. One number per quantity.
#' @param mcse_target What it should be at most.
#' @param datasets_now How many datasets it is measured from.
#' @returns The total number of datasets, not the extra ones.
#' @family running
#' @export
#' @examples
#' needed_for_mcse(0.10, 0.05, datasets_now = 50)
needed_for_mcse <- function(mcse_now, mcse_target, datasets_now) {
  # signif(): 200.0000000001 is 200, not 201
  ceiling(signif(datasets_now * (mcse_now / mcse_target)^2, 10))
}


#' Monte Carlo standard error of a mean
#'
#' What [measure_mcse()] measures: with `measure_mcse(0.015)`, a setting runs
#' until the MCSE of its mean is at most 0.015. For a mean that is `sd(x) /
#' sqrt(length(x))`, and for a column of `TRUE` and `FALSE`, or 1 and 0,
#' [mcse_proportion()].
#'
#' It needs one column in `measured`, with one number per dataset. With methods
#' there is an MCSE for each. When the analysis gives more, such as an estimate
#' for every slope, you decide what must be precise enough: make a measure of your
#' own with [create_measure()].
#'
#' @param results A data frame, with a column `dataset`.
#' @param measured The name of the column that the analysis put in `measured`.
#'   [run_simulations()] fills this in.
#' @returns A number per mean: one, or one for each `task` and `method`.
#' @family running
#' @export
#' @examples
#' results <- data.frame(
#'   dataset = rep(1:20, each = 2),
#'   method = c("a", "b"),
#'   value = rnorm(40)
#' )
#' mcse_of_means(results)
mcse_of_means <- function(
  results,
  measured = setdiff(names(results), c("task", "method", "dataset"))
) {
  own <- "For more, say yourself what must be precise enough, with {.fn create_measure}."
  if (length(measured) != 1) {
    cli::cli_abort(c(
      "{.fn measure_mcse} needs one column in {.code measured}, and it has {length(measured)}{?/: /: }{.code {measured}}.",
      i = own
    ))
  }
  x <- results[[measured]]
  if (!is.numeric(x) && !is.logical(x)) {
    cli::cli_abort(
      "{.fn measure_mcse} needs numbers, and {.code {measured}} in {.code measured} has none."
    )
  }
  if (!all(is.finite(x))) {
    cli::cli_abort(
      "{.code measured} has missing or infinite values in the column {.code {measured}}."
    )
  }
  belongs_to <- results[intersect(c("task", "method"), names(results))]
  # a number for each mean, in the order of the rows
  means <- do.call(paste, c(list(rep("", nrow(results))), unname(belongs_to)))
  if (anyDuplicated(data.frame(means, results$dataset))) {
    cli::cli_abort(c(
      "{.fn measure_mcse} needs one number per dataset, and {.code measured} has several.",
      i = own
    ))
  }
  vapply(split(x, match(means, unique(means))), mcse_of_mean, 1) |> unname()
}

## A column of 1 and 0 is one of TRUE and FALSE
mcse_of_mean <- function(x) {
  if (all(x %in% c(0, 1))) {
    mcse_proportion(x)
  } else {
    stats::sd(x) / sqrt(length(x))
  }
}


## ---- What a task gets of its measure ----------------------------------

##   starts_with(row)   how many datasets a task gets at first. `row`: its row
##                      of the plan
##   first_round(row)   how many of these an estimate runs
##   measured           FALSE: its datasets are enough, and nobody reads their
##                      results for it
##   measure            `precision` of the measure: how precise the results are.
##                      That of this package also gets the names of the columns in
##                      `measured`
##   needed             how many datasets that takes, a function
##   own                TRUE: a function of the study
target_of <- function(measure) {
  if (is.null(measure$precision)) {
    return(fixed_number)
  }
  first <- function(row) row$first
  list(
    starts_with = first,
    first_round = first,
    measured = TRUE,
    measure = measure$precision,
    needed = measure$needed,
    own = !identical(measure$precision, mcse_of_means)
  )
}

fixed_number <- list(
  starts_with = function(row) row$target,
  first_round = function(row) min(row$batch, row$target),
  measured = FALSE,
  own = FALSE
)
