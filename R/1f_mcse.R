#' Monte Carlo standard error of a proportion
#'
#' For a proportion, such as coverage, power or a type I error rate. A plan with
#' `target_type` `mcse` uses it for the mean of a column of `TRUE` and `FALSE`; see [plans].
#'
#' The usual formula, `sqrt(p * (1 - p) / n)`, is 0 when all datasets agree. A
#' study would then stop as if it knew the proportion exactly: with a true
#' coverage of 95%, 10 of 10 intervals cover in 6 of 10 runs. So this adds two
#' successes and two failures first (Agresti & Coull, 1998). With many datasets
#' that makes no difference.
#'
#' For a mean, use `sd(x) / sqrt(length(x))`, and for anything else [bootstrap_mcse()].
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

#' Monte Carlo standard error by a bootstrap
#'
#' How much would the results of a study change with other datasets? For a mean there
#' is a formula, `sd(x) / sqrt(length(x))`. This works for anything you can
#' calculate from the datasets, such as an SD, a median, a ratio or a slope. A plan
#' with `target_type` `mcse` or `relative_mcse` uses it when the study has a function
#' `estimates()`; see [plans].
#'
#' It draws as many datasets as there are, with replacement, calculates the
#' estimates again, and repeats that. Their SD is the standard error. Datasets are drawn
#' whole, so methods that were compared on the same data stay together, and apart
#' for every task. A dataset that is drawn twice counts as two datasets.
#'
#' With fewer than about 15 datasets it is often too small, most of all for medians.
#'
#' @param results A data frame with a column `dataset`, and `task` if there are several.
#' @param estimates A function of `results` that returns one or more numbers, always
#'   the same ones in the same order.
#' @param times How often the datasets are drawn. With 1000 the standard error itself is
#'   known to about 2%.
#' @param seed The same seed gives the same answer. The random numbers of the rest of
#'   your code do not change.
#' @returns A standard error per estimate.
#' @family running
#' @export
#' @examples
#' results <- data.frame(dataset = 1:200, estimate = rnorm(200))
#' bootstrap_mcse(results, function(results) mean(results$estimate))
#' sd(results$estimate) / sqrt(200) # the formula for a mean
#' bootstrap_mcse(results, function(results) sd(results$estimate))
bootstrap_mcse <- function(results, estimates, times = 1000, seed = 0) {
  tasks <- if ("task" %in% names(results)) results$task else rep("one", nrow(results))
  rows <- lapply(split(seq_len(nrow(results)), tasks), function(rows) {
    unname(split(rows, results$dataset[rows]))
  })
  first <- estimates(results)
  if (!is.numeric(first) || length(first) == 0) {
    stop("estimates() must return one or more numbers", call. = FALSE)
  }
  drawn <- withr::with_seed(seed, {
    vapply(
      seq_len(times),
      function(time) {
        chosen <- lapply(rows, function(datasets) {
          datasets[sample.int(length(datasets), replace = TRUE)]
        })
        again <- rows_of(results, unlist(chosen, use.names = FALSE))
        again$dataset <- unlist(lapply(chosen, function(x) rep(seq_along(x), lengths(x))))
        as.numeric(estimates(again))
      },
      numeric(length(first))
    )
  })
  drawn <- matrix(drawn, nrow = length(first))
  stats::setNames(apply(drawn, 1, stats::sd), names(first))
}

## results[rows, ], without the row names: making those takes most of the time
rows_of <- function(results, rows) {
  columns <- lapply(results, `[`, rows)
  structure(columns, class = class(results), row.names = .set_row_names(length(rows)))
}
