# How many datasets would reach a target?

For the functions in a plan's `target_type`; see
[plans](https://dm-k1.github.io/SimScheduler/reference/plans.md). An
MCSE is a spread divided by the square root of the number of datasets,
and the spread stays about the same. So half the MCSE takes four times
the datasets.

## Usage

``` r
datasets_needed(mcse_now, mcse_target, datasets_now)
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
[`run_plans()`](https://dm-k1.github.io/SimScheduler/reference/run_plans.md)
measures again when the new datasets are back. A precision that shrinks
in another way needs a calculation of its own.

## See also

Other running:
[`create_plan()`](https://dm-k1.github.io/SimScheduler/reference/create_plan.md),
[`example_study()`](https://dm-k1.github.io/SimScheduler/reference/example_study.md),
[`mcse_proportion()`](https://dm-k1.github.io/SimScheduler/reference/mcse_proportion.md),
[`plans`](https://dm-k1.github.io/SimScheduler/reference/plans.md),
[`read_study()`](https://dm-k1.github.io/SimScheduler/reference/read_study.md),
[`run_plans()`](https://dm-k1.github.io/SimScheduler/reference/run_plans.md)

## Examples

``` r
datasets_needed(0.10, 0.05, datasets_now = 50)
#> [1] 200
```
