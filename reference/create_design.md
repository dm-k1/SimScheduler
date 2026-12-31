# What a study varies

`create_design()` makes a row for every combination of the values you
give it. For rows that do not combine, make a design of each and put
them together with [`rbind()`](https://rdrr.io/r/base/cbind.html), or
[`dplyr::bind_rows()`](https://dplyr.tidyverse.org/reference/bind_rows.html)
when they have other columns. Any data frame will do.

## Usage

``` r
create_design(...)
```

## Arguments

- ...:

  The arguments of the study's functions, each with one or more values,
  such as `n = c(50, 200)` for two rows, and columns `label_...` for the
  results tables; see
  [studies](https://dm-k1.github.io/SimScheduler/reference/studies.md).

## Value

A data frame. The first column changes slowest.

## Details

A design holds only text, numbers, `TRUE` and `FALSE`. A formula, a
model or a function is an error: make it in the study's file, and give
its name. So is a number that is almost whole, because a calculation
such as `0.29 * 100` gives 28.999999999999996, and
[`rnorm()`](https://rdrr.io/r/stats/Normal.html) then makes 28 numbers:
use `round(0.29 * 100)`.

## See also

Other running:
[`create_plan()`](https://dm-k1.github.io/SimScheduler/reference/create_plan.md),
[`example_study()`](https://dm-k1.github.io/SimScheduler/reference/example_study.md),
[`mcse_of_means()`](https://dm-k1.github.io/SimScheduler/reference/mcse_of_means.md),
[`mcse_proportion()`](https://dm-k1.github.io/SimScheduler/reference/mcse_proportion.md),
[`needed_for_mcse()`](https://dm-k1.github.io/SimScheduler/reference/needed_for_mcse.md),
[`read_study()`](https://dm-k1.github.io/SimScheduler/reference/read_study.md),
[`run_simulations()`](https://dm-k1.github.io/SimScheduler/reference/run_simulations.md),
[`simulation()`](https://dm-k1.github.io/SimScheduler/reference/simulation.md),
[`studies`](https://dm-k1.github.io/SimScheduler/reference/studies.md),
[`watch_progress()`](https://dm-k1.github.io/SimScheduler/reference/watch_progress.md)

## Examples

``` r
create_design(shape = c("normal", "skewed"), n = c(10, 50))
#>    shape  n
#> 1 normal 10
#> 2 normal 50
#> 3 skewed 10
#> 4 skewed 50

rbind(
  create_design(prior = c("wide", "narrow"), n = 50, k = 3),
  create_design(prior = c("wide", "narrow"), n = 200, k = 8)
)
#>    prior   n k
#> 1   wide  50 3
#> 2 narrow  50 3
#> 3   wide 200 8
#> 4 narrow 200 8
```
