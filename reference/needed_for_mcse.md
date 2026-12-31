# How many datasets would reach a target?

The default of `datasets_needed` in
[`simulation()`](https://dm-k1.github.io/SimScheduler/reference/simulation.md).
An MCSE is a spread divided by the square root of the number of
datasets, and the spread stays about the same. So half the MCSE takes
four times the datasets.

## Usage

``` r
needed_for_mcse(mcse_now, mcse_target, datasets_now)
```

## Arguments

- mcse_now:

  The Monte Carlo standard error now. One number per quantity.

- mcse_target:

  What it should be at most.

- datasets_now:

  How many datasets it is measured from.

## Value

The total number of datasets, not the extra ones.

## Details

It is an estimate, because the spread is one too. That is why
[`run_simulations()`](https://dm-k1.github.io/SimScheduler/reference/run_simulations.md)
measures again when the new datasets are back. A precision that shrinks
in another way needs a calculation of its own.

## See also

Other running:
[`create_design()`](https://dm-k1.github.io/SimScheduler/reference/create_design.md),
[`create_plan()`](https://dm-k1.github.io/SimScheduler/reference/create_plan.md),
[`example_study()`](https://dm-k1.github.io/SimScheduler/reference/example_study.md),
[`mcse_of_means()`](https://dm-k1.github.io/SimScheduler/reference/mcse_of_means.md),
[`mcse_proportion()`](https://dm-k1.github.io/SimScheduler/reference/mcse_proportion.md),
[`read_study()`](https://dm-k1.github.io/SimScheduler/reference/read_study.md),
[`run_simulations()`](https://dm-k1.github.io/SimScheduler/reference/run_simulations.md),
[`simulation()`](https://dm-k1.github.io/SimScheduler/reference/simulation.md),
[`studies`](https://dm-k1.github.io/SimScheduler/reference/studies.md),
[`watch_progress()`](https://dm-k1.github.io/SimScheduler/reference/watch_progress.md)

## Examples

``` r
needed_for_mcse(0.10, 0.05, datasets_now = 50)
#> [1] 200
```
