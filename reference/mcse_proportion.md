# Monte Carlo standard error of a proportion

For a proportion, such as coverage, power or a type I error rate.
[`mcse_of_means()`](https://dm-k1.github.io/SimScheduler/reference/mcse_of_means.md)
uses it for every column of `TRUE` and `FALSE`, or 1 and 0.

## Usage

``` r
mcse_proportion(x)
```

## Arguments

- x:

  A logical vector, or one of 0 and 1, without missing values: one value
  per dataset.

## Value

One number.

## Details

The usual formula, `sqrt(p * (1 - p) / n)`, is 0 when all datasets
agree. A study would then stop as if it knew the proportion exactly:
with a true coverage of 95%, 10 of 10 intervals cover in 6 of 10 runs.
So this adds two successes and two failures first (Agresti & Coull,
1998). With many datasets that makes no difference.

For a mean, use `sd(x) / sqrt(length(x))`.

## References

Agresti, A., & Coull, B. A. (1998). Approximate is better than "exact"
for interval estimation of binomial proportions. *The American
Statistician, 52*(2), 119-126.
[doi:10.1080/00031305.1998.10480550](https://doi.org/10.1080/00031305.1998.10480550)

## See also

Other running:
[`create_design()`](https://dm-k1.github.io/SimScheduler/reference/create_design.md),
[`create_plan()`](https://dm-k1.github.io/SimScheduler/reference/create_plan.md),
[`example_study()`](https://dm-k1.github.io/SimScheduler/reference/example_study.md),
[`mcse_of_means()`](https://dm-k1.github.io/SimScheduler/reference/mcse_of_means.md),
[`needed_for_mcse()`](https://dm-k1.github.io/SimScheduler/reference/needed_for_mcse.md),
[`read_study()`](https://dm-k1.github.io/SimScheduler/reference/read_study.md),
[`run_simulations()`](https://dm-k1.github.io/SimScheduler/reference/run_simulations.md),
[`simulation()`](https://dm-k1.github.io/SimScheduler/reference/simulation.md),
[`studies`](https://dm-k1.github.io/SimScheduler/reference/studies.md),
[`watch_progress()`](https://dm-k1.github.io/SimScheduler/reference/watch_progress.md)

## Examples

``` r
mcse_proportion(rep(c(TRUE, FALSE), c(950, 50)))
#> [1] 0.006993903
mcse_proportion(rep(TRUE, 10)) # not 0
#> [1] 0.09352195
```
