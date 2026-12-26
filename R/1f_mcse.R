#' Monte Carlo standard error of a proportion
#'
#' For a proportion, such as coverage, power or a type I error rate. A plan with
#' `target_type` `mcse` uses it for every column of `TRUE` and `FALSE`; see [plans].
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
