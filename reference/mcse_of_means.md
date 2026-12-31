# Monte Carlo standard error of every mean

For `stop_rule` in
[`simulation()`](https://dm-k1.github.io/SimScheduler/reference/simulation.md):
with `target = 0.015`, a task runs until the MCSE of every mean is at
most 0.015. For a mean that is `sd(x) / sqrt(length(x))`, and for a
column of `TRUE` and `FALSE`, or 1 and 0,
[`mcse_proportion()`](https://dm-k1.github.io/SimScheduler/reference/mcse_proportion.md).
It is measured for every numeric column of `measured`, apart for every
combination of its other columns.

## Usage

``` r
mcse_of_means(
  results,
  measured = setdiff(names(results), c("task", "method", "dataset"))
)
```

## Arguments

- results:

  A data frame, with a column `dataset`.

- measured:

  The names of the columns that the analysis put in `measured`.
  [`run_simulations()`](https://dm-k1.github.io/SimScheduler/reference/run_simulations.md)
  fills this in.

## Value

A number per mean.

## See also

Other running:
[`create_design()`](https://dm-k1.github.io/SimScheduler/reference/create_design.md),
[`create_plan()`](https://dm-k1.github.io/SimScheduler/reference/create_plan.md),
[`example_study()`](https://dm-k1.github.io/SimScheduler/reference/example_study.md),
[`mcse_proportion()`](https://dm-k1.github.io/SimScheduler/reference/mcse_proportion.md),
[`needed_for_mcse()`](https://dm-k1.github.io/SimScheduler/reference/needed_for_mcse.md),
[`read_study()`](https://dm-k1.github.io/SimScheduler/reference/read_study.md),
[`run_simulations()`](https://dm-k1.github.io/SimScheduler/reference/run_simulations.md),
[`simulation()`](https://dm-k1.github.io/SimScheduler/reference/simulation.md),
[`studies`](https://dm-k1.github.io/SimScheduler/reference/studies.md),
[`watch_progress()`](https://dm-k1.github.io/SimScheduler/reference/watch_progress.md)

## Examples

``` r
results <- data.frame(
  dataset = rep(1:20, each = 2),
  method = c("a", "b"),
  value = rnorm(40)
)
mcse_of_means(results)
#> [1] 0.2695798 0.2033391
```
