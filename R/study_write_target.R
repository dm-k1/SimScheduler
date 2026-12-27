#' Monte Carlo standard error of a proportion
#'
#' For a proportion, such as coverage, power or a type I error rate. A plan with
#' `target_type` `mcse` uses it for every column of `TRUE` and `FALSE`, or 1 and 0; see [plans].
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
    stop("`x` must be TRUE or FALSE (or 1 or 0) for every dataset", call. = FALSE)
  }
  n <- length(x) + 4
  p <- (sum(x) + 2) / n
  sqrt(p * (1 - p) / n)
}

#' How many datasets would reach a target?
#'
#' For the functions in a plan's `target_type`; see [plans]. An MCSE is a spread divided by the
#' square root of the number of datasets, and the spread stays about the same. So half the MCSE
#' takes four times the datasets.
#'
#' It is an estimate, because the spread is one too. That is why [run_plans()] measures again
#' when the new datasets are back. A precision that shrinks in another way needs a calculation
#' of its own.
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
